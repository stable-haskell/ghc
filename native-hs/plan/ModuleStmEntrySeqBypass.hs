-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Whole-entry retry-bypass STM spine for @$entryRetryBypass@ in the
-- captured @CatchStmEntry@ frontend output.
--
-- SOURCE ONLY: this module recognizes the exact 'Jstg.Ast' shape and
-- mints complete methods through the EXISTING native scheduling\/case\/
-- capture machinery. It performs no producer\/collection\/envelope\/
-- validator edits (see the seam proposal below, which the parent
-- applies), never invents RTS APIs, and never weakens an existing
-- refusal.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@):
--
-- @
-- entryRetryBypass _ s0 = case atomically# bypassProtected s0 of
--   (# s1, I# r #) -> (# s1, r #)
-- @
--
-- * the entry body itself IS the @atomically#@ case (no outer
--   @newTVar#@, no @readTVarIO#@ observe, no arithmetic tail);
-- * the scrutinee applies the owned action global DIRECTLY — no
--   sat let, because the worker takes no runtime argument (only the
--   erased state token), so there is nothing to capture;
-- * the lifted box binds through the @MkSolo#@ alternative and is
--   unboxed through the source-declared single-int constructor;
-- * the terminal is the @MkSolo#@ wrap of the unboxed int (the
--   frontend's value convention for terminal unboxed ints, mirroring
--   the proven entry-seq tail);
-- * the entry publishes the final word into @Fiber.w[0]@ and returns
--   the dispatcher status @Abi.RETURN@ (2).
--
-- The worker (@bypassProtected@) is an owned non-recursive top-level
-- closure of exactly one formal (the erased void formal); its body —
-- the @catchRetry#@ application over the left\/right branches — stays
-- sibling-owned. The entry only needs its arity and its @infos@
-- placement.
--
-- The right branch (@bypassRight@) is a branch VALUE of that
-- sibling-owned worker: a lifted closure of one erased void formal
-- whose body cases directly on the owned unboxed worker application
-- and reboxes the int through one non-recursive box let, ending in
-- the @MkSolo#@ terminal. It carries the retry-bypass 11 value (the
-- literal lives in the applied @$wbypassRight@ worker; the branch
-- reboxes the worker's int result), shares the family's worker-call
-- plus @MkSolo#@ idiom, and matches no other lane (no sat let, no
-- primop application, no int-word lane), so the family proves it
-- with 'bypassBranchDiagnosis' and lowers it with
-- 'lowerBypassBranchMethods'.
--
-- The box let is an inline constructor right-hand side in a
-- non-recursive single-bind group (the capture spells @rec false@
-- with one bind whose right-hand side is @kind con@), never a
-- closure: it allocates inline in the resume and mints no private
-- row and no private method. The placed method set is exactly the
-- single entry block plus the one word-result resume block.
--
-- The branch is the live handler of @bypassProtected@: that worker
-- applies @catchRetry#@ over the left\/right branches with the
-- branch itself as the right argument, so the placed branch method
-- is the method the sibling worker's handler position names.
--
-- Lifted\/unlifted discipline: the entry binder is declared lifted
-- and the entry result rides the int word lane, while the
-- @atomically#@ scrutinee result is lifted (the box). The two are
-- validated independently: the scrutinee must spell @[lifted]@ on
-- its own (the entry declaration is never substituted onto it), and
-- the entry result must spell @[int]@.
--
-- Explicit-stack discipline: no live Haskell value waits out an RTS
-- enter call in a Java local. The entry method builds the action
-- @Pap@ (through the existing 'satCaptureOps' cloning constructor
-- with an empty environment), reserves, installs the resume point,
-- pushes the @AtomicallyFrame@, and enters the action. The
-- atomically result box is forced AFTER commit (as the source @case@
-- on the @atomically#@ result is outside the transaction, not inside
-- STM): the force resume stages the box from @r[0]@ and ENTERs it
-- through the existing explicit case ENTER\/resume protocol, and the
-- terminal unboxes the forced WHNF value. Lifted @Int@ can be a
-- @Thunk@, so the force resume never casts the unforced box. A retry
-- park keeps the Haskell-stack saves below the re-pushed
-- @AtomicallyFrame@, so wake resumes through RTS-side
-- @AtomicallyResume@ with the saves intact. There is no @TVar#@ to
-- save: the bypass closes over nothing.
--
-- Logical-VOID-arity\/physical-bank discipline (ADR0018): the
-- declared formal arity is 1 (@["void"]@) while the entry method
-- takes 0W0R (nothing rides the Fiber banks into the entry), the
-- force resume takes 0W1R (the atomically result box in @r[0]@) with
-- 0W0R saved, and the terminal takes 0W1R (the forced value) with
-- 0W0R saved.
--
-- Method set: exactly three methods under the shared entry binding,
-- the entry (@b\<E\>@, @Function@), the force resume (@b\<R\>@ with
-- @R = E+1@, @ReturnPoint@, one incoming ref, zero saved refs) and
-- the terminal resume (@b\<F\>@ with @F = E+2@, @ReturnPoint@, one
-- incoming ref, zero saved refs). The collection join expects all
-- three methods under the one binding.
module ModuleStmEntrySeqBypass
  ( BypassShape (..)
  , BypassBranchShape (..)
  , bypassShape
  , bypassFacts
  , bypassDiagnosis
  , bypassBranchShape
  , bypassBranchFacts
  , bypassBranchDiagnosis
  , bypassBranchResumes
  , bypassBranchMethodInfos
  , bypassBranchResumeInfos
  , bypassBranchOperandRefs
  , lowerBypassBranchEntry
  , lowerBypassBranchResume
  , lowerBypassBranchMethods
  , checkStmEntrySeqBypassBranchJoin
  , proposedStmEntrySeqBypassAdmissions
  , bypassResumes
  , bypassMethodInfos
  , bypassResumeInfos
  , bypassOperandRefs
  , lowerStmEntrySeqBypassMethods
  , lowerStmEntrySeqBypassEntry
  , lowerStmEntrySeqBypassForce
  , lowerStmEntrySeqBypassTerminal
  , checkStmEntrySeqBypassJoin
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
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
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt, AlgAlt)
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
import ModuleStmApp
  ( AtomicallyAppShape (..)
  , atomicallyAppDiagnosis
  )

family :: String
family = "stm retry-bypass"

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted void operand. Same
-- spelling the sibling STM lanes pin.
voidGlobal :: AstIdent
voidGlobal =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | The unboxed-tuple result constructor every single-value case in
-- this family scrutinizes (same spelling the sibling sat-action
-- lowering pins).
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

-- | An erased local void formal: a local @v@-namespace binder with no
-- representations.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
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

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). The name collectors below
-- accumulate through a difference list instead of left-nested '(++)'
-- appends, so each body is traversed once; 'primCounts' fuses the
-- per-primop traversals into one frequency 'Map' shared by every
-- probe of that body. Emission order and refusal behavior are
-- unchanged.
-- | Every primop name occurring anywhere in an expression body.
collectOpNamesD :: AstExpr -> [String] -> [String]
collectOpNamesD expr rest = case expr of
  AstApp _ _ -> rest
  AstLit _ -> rest
  AstCon _ _ _ -> rest
  AstOp op _ _ _ -> case op of
    PrimOp name -> name : rest
    _ -> rest
  AstCase scrut _ _ alts ->
    collectOpNamesD scrut (foldr (\alt acc -> collectAltOpNamesD alt acc) rest alts)
  AstLet _ binds body ->
    foldr (\bind acc -> collectBindOpNamesD bind acc) (collectOpNamesD body rest) binds
  AstLetNoEscape _ binds body ->
    foldr (\bind acc -> collectBindOpNamesD bind acc) (collectOpNamesD body rest) binds
  AstTick _ body -> collectOpNamesD body rest

collectAltOpNamesD :: AstAlt -> [String] -> [String]
collectAltOpNamesD (AstAlt _ _ rhs) rest = collectOpNamesD rhs rest

collectBindOpNamesD :: AstBind -> [String] -> [String]
collectBindOpNamesD (AstBind _ rhs) rest = case rhs of
  AstClosure _ _ _ _ body _ _ -> collectOpNamesD body rest
  AstConRhs _ _ _ _ -> rest

-- | Occurrences of every primop in a body, indexed once per body.
primCounts :: AstExpr -> Map.Map String Int
primCounts body = Map.fromListWith (+) [(name, 1) | name <- collectOpNamesD body []]

-- ------------------------------------------------- spine shape proof

-- | Facts for one retry-bypass entry: the entry, the owned action
-- worker applied directly in the @atomically#@ scrutinee, the
-- unboxed result int, and the shared single-int box constructor.
data BypassShape = BypassShape
  { bsEntry :: LM.Identity
  , bsWorker :: AstIdent
  , bsWorkerKey :: LM.Identity
  , bsInt :: AstIdent
  , bsBoxCon :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a retry-bypass entry by its full inventory identity.
-- Generated names play no role.
bypassShape :: AstDoc -> LM.Identity -> Bool
bypassShape doc wanted =
  either (const False) (const True) (bypassDiagnosis doc wanted)

-- | Total recognition over 'bypassDiagnosis'.
bypassFacts :: AstDoc -> LM.Identity -> Maybe BypassShape
bypassFacts doc wanted =
  either (const Nothing) Just (bypassDiagnosis doc wanted)

-- | Diagnose one identity against the retry-bypass family: 'Right'
-- carries the entry, worker, binder and constructor facts; 'Left'
-- names the first source deviation.
bypassDiagnosis :: AstDoc -> LM.Identity -> Either String BypassShape
bypassDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " entry identity is outside the source module inventory"))
  (binder, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " entry is not a closure")
    AstClosure update _ _ args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left (family ++ " entry is not a reentrant closure"))
      unless (binderReps binder == [AstRep "lifted"])
        (Left (family ++ " entry binder is not lifted"))
      entryFormal <- case args of
        [formal]
          | isVoidFormal formal -> Right formal
          | otherwise -> Left (family ++ " entry does not take exactly one erased void formal")
        _ -> Left (family ++ " entry does not take exactly one erased void formal")
      unless (typeReps == Just [AstRep "int"])
        (Left (family ++ " entry result is not the int word lane"))
      unless (deadEnd == Nothing)
        (Left (family ++ " entry carries a dead-end marker"))
      atomShape <- atomicallyAppDiagnosis doc wanted
      unless (not (aaaHasNewTVarOuter atomShape)
          && not (aaaHasReadTVarIO atomShape)
          && not (aaaHasIntArith atomShape))
        (Left (family ++ " entry is not the no-newTVar retry-bypass family"))
      (workerIdent, workerKey, boxBind, unboxCont) <-
        checkBypassAtomically doc body entryFormal
      checkWorker doc workerIdent
      (boxCon, intBind, termCont) <- checkIntUnbox doc unboxCont boxBind
        "atomically result unbox does not case the atomically box"
      _ <- checkTerminal termCont intBind
      -- See Note [B3 Native Plan Stm Perf]: one frequency index per
      -- body serves all five probes instead of five traversals.
      let primIx = primCounts body
          countPrimIx name = Map.findWithDefault 0 name primIx
      unless (countPrimIx "atomically#" == 1)
        (Left (family ++ " entry does not bind exactly one atomically site"))
      unless (countPrimIx "newTVar#" == 0)
        (Left (family ++ " entry binds a newTVar site"))
      unless (countPrimIx "readTVarIO#" == 0)
        (Left (family ++ " entry binds a readTVarIO site"))
      unless (countPrimIx "*#" == 0)
        (Left (family ++ " entry binds a multiply site"))
      unless (countPrimIx "+#" == 0)
        (Left (family ++ " entry binds an add site"))
      Right (BypassShape wanted workerIdent workerKey intBind boxCon)

-- | The @atomically#@ case that IS the entry body: the scrutinee
-- applies the owned action global directly (no sat let — the worker
-- takes no runtime argument, so there is nothing to capture),
-- binding the lifted box through the @MkSolo#@ alternative. The
-- declared lifted entry result is never substituted onto the
-- scrutinee: the scrutinee must spell @[lifted]@ on its own.
checkBypassAtomically :: AstDoc -> AstExpr -> AstBinder
  -> Either String (AstIdent, LM.Identity, AstIdent, AstExpr)
checkBypassAtomically doc body entryFormal = case body of
  AstCase (AstOp (PrimOp "atomically#") [AstVar actUse, AstVar tokUse] [AstRep "lifted"] _)
      dsBind (MultiAlt 1) [AstAlt (DataAlt altC) [boxBind] cont] -> do
    unless (altC == mkSoloCon)
      (Left (family ++ " atomically alternative does not case on MkSolo#"))
    unless (binderReps dsBind == [AstRep "lifted"] && validLocal (binderIdent dsBind))
      (Left (family ++ " atomically case binder is not one lifted local"))
    unless (binderReps boxBind == [AstRep "lifted"] && validLocal (binderIdent boxBind))
      (Left (family ++ " atomically box binder is not one lifted local"))
    unless (isEntryVoid tokUse entryFormal)
      (Left (family ++ " atomically void token is not the erased void token"))
    workerKey <- case bindingIdentity actUse of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " action worker is outside the source module"))
        Right key
      Nothing -> Left (family ++ " atomically action is not an owned top-level value")
    Right (actUse, workerKey, binderIdent boxBind, cont)
  AstCase (AstOp (PrimOp name) _ _ _) _ _ _ ->
    Left (family ++ " entry body scrutinee names a different primop: " ++ name)
  AstCase _ _ _ _ ->
    Left (family ++ " entry body scrutinee is not the atomically primop application")
  _ -> Left (family ++ " entry body is not the atomically case")

-- | The applied worker: an owned non-recursive top-level closure of
-- exactly one formal (the erased void formal — the worker takes no
-- runtime argument). The worker body itself stays sibling-owned
-- (the @catchRetry#@ application over the left\/right branches);
-- the entry only needs its arity and its @infos@ placement.
checkWorker :: AstDoc -> AstIdent -> Either String ()
checkWorker doc worker = do
  key <- case bindingIdentity worker of
    Just key -> Right key
    Nothing -> Left (family ++ " action worker is not a top-level value")
  unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
    (Left (family ++ " action worker is outside the source module"))
  (_, rhs) <- lookupTopEntry doc key
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " action worker is not a closure")
    AstClosure update _ _ args _ _ _ -> do
      unless (update == "reentrant")
        (Left (family ++ " action worker is not a reentrant closure"))
      case args of
        [voidFormal]
          | isVoidFormal voidFormal -> Right ()
          | otherwise -> Left (family ++ " action worker does not take exactly one erased void formal")
        _ -> Left (family ++ " action worker does not take exactly one erased void formal")

-- | One single-int unbox: the scrutinee cases the given box binder
-- through the algebraic alternative of the source-declared
-- single-int constructor, binding the int local.
checkIntUnbox :: AstDoc -> AstExpr -> AstIdent -> String
  -> Either String (AstIdent, AstIdent, AstExpr)
checkIntUnbox doc expr boxWant what = case expr of
  AstCase (AstApp boxFun []) _ (AlgAlt _) [AstAlt (DataAlt con) [intBind] cont]
    | boxFun == boxWant
    , binderReps intBind == [AstRep "int"] && validLocal (binderIdent intBind) ->
        case [() | AstConstructor decl _ _ 1 (FieldReps [AstRep "int"]) <- astConstructors doc
                 , decl == con] of
          [_] -> Right (con, binderIdent intBind, cont)
          [] -> Left (family ++ " unbox constructor is not a source-declared single-int constructor")
          _ -> Left (family ++ " unbox constructor declaration is ambiguous")
  _ -> Left (family ++ " " ++ what)

-- | The terminal: the @MkSolo#@ wrap of the unboxed int (the
-- frontend's value convention for a terminal unboxed int, mirroring
-- the proven entry-seq tail). The wrap applies to the unbox binder
-- itself, never to a stale binder.
checkTerminal :: AstExpr -> AstIdent -> Either String AstIdent
checkTerminal term intWant = case term of
  AstCon wrapCon [AstVar intUse] _
    | wrapCon == mkSoloCon, intUse == intWant -> Right intWant
  _ -> Left (family ++ " terminal is not the MkSolo wrap of the unboxed int")

-- ------------------------------------------- branch value proof

-- | Facts for one retry-bypass branch value: the entry, the owned
-- unboxed worker applied directly in the case scrutinee, the
-- unboxed result int, and the shared single-int box constructor.
data BypassBranchShape = BypassBranchShape
  { bbEntry :: LM.Identity
  , bbWorker :: AstIdent
  , bbWorkerKey :: LM.Identity
  , bbInt :: AstIdent
  , bbBoxCon :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a retry-bypass branch value by its full inventory
-- identity. Generated names play no role.
bypassBranchShape :: AstDoc -> LM.Identity -> Bool
bypassBranchShape doc wanted =
  either (const False) (const True) (bypassBranchDiagnosis doc wanted)

-- | Total recognition over 'bypassBranchDiagnosis'.
bypassBranchFacts :: AstDoc -> LM.Identity -> Maybe BypassBranchShape
bypassBranchFacts doc wanted =
  either (const Nothing) Just (bypassBranchDiagnosis doc wanted)

-- | Diagnose one identity against the retry-bypass branch family:
-- 'Right' carries the entry, worker, binder and constructor facts;
-- 'Left' names the first source deviation. The branch is a lifted
-- closure of exactly one erased void formal closing over nothing;
-- its body cases on the owned worker application (the single void
-- token as the only argument) through the @MkSolo#@ alternative
-- binding the int local, reboxes through one non-recursive box let,
-- and ends in the @MkSolo#@ terminal.
bypassBranchDiagnosis :: AstDoc -> LM.Identity -> Either String BypassBranchShape
bypassBranchDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " entry identity is outside the source module inventory"))
  (binder, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " branch value is not a closure")
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left (family ++ " branch value is not a reentrant closure"))
      unless (binderReps binder == [AstRep "lifted"])
        (Left (family ++ " branch binder is not lifted"))
      entryFormal <- case args of
        [formal]
          | isVoidFormal formal -> Right formal
          | otherwise -> Left (family ++ " branch value does not take exactly one erased void formal")
        _ -> Left (family ++ " branch value does not take exactly one erased void formal")
      unless (typeReps == Just [AstRep "lifted"])
        (Left (family ++ " branch value result is not lifted"))
      unless (deadEnd == Nothing)
        (Left (family ++ " branch value carries a dead-end marker"))
      unless (free == [])
        (Left (family ++ " branch value closes over a free variable"))
      (workerIdent, workerKey, intBind, boxCon) <-
        checkBranchCase doc body entryFormal
      checkWorker doc workerIdent
      Right (BypassBranchShape wanted workerIdent workerKey intBind boxCon)

-- | The worker case: the scrutinee applies the owned unboxed worker
-- directly to the single erased void token (no sat let — the worker
-- takes no runtime argument, so there is nothing to capture),
-- binding the int local through the @MkSolo#@ alternative. The
-- alternative body reboxes through one non-recursive box let and
-- ends in the @MkSolo#@ terminal.
checkBranchCase :: AstDoc -> AstExpr -> AstBinder
  -> Either String (AstIdent, LM.Identity, AstIdent, AstIdent)
checkBranchCase doc body entryFormal = case body of
  AstCase (AstApp workerFun [tokUse]) caseBinder (MultiAlt 1)
      [AstAlt (DataAlt altC) [intBind] cont] -> do
    unless (altC == mkSoloCon)
      (Left (family ++ " branch alternative does not case on MkSolo#"))
    unless (binderReps caseBinder == [AstRep "int"] && validLocal (binderIdent caseBinder))
      (Left (family ++ " branch case binder is not one int local"))
    unless (binderReps intBind == [AstRep "int"] && validLocal (binderIdent intBind))
      (Left (family ++ " branch int binder is not one int local"))
    case tokUse of
      AstVar tokIdent -> unless (isEntryVoid tokIdent entryFormal)
        (Left (family ++ " branch void token is not the erased void token"))
      AstLitArg _ -> Left (family ++ " branch void token is not the erased void token")
    workerKey <- case bindingIdentity workerFun of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " branch worker is outside the source module"))
        Right key
      Nothing -> Left (family ++ " branch worker is not an owned top-level value")
    (_, boxCon) <- case cont of
      AstLet False [AstBind boxBinder boxRhs] terminal -> do
        con <- checkBranchBox doc intBind boxRhs
        _ <- checkTerminal terminal (binderIdent boxBinder)
        Right (boxBinder, con)
      AstLet False _ _ ->
        Left (family ++ " branch box let does not bind exactly one box")
      AstLet True _ _ ->
        Left (family ++ " branch box group is recursive")
      _ -> Left (family ++ " branch alternative body is not the box let")
    Right (workerFun, workerKey, binderIdent intBind, boxCon)
  AstCase (AstApp _ _) _ _ _ ->
    Left (family ++ " branch scrutinee is not the single void application")
  AstCase _ _ _ _ ->
    Left (family ++ " branch scrutinee is not the worker application")
  _ -> Left (family ++ " branch value body is not the worker case")

-- | The rebox: one non-recursive constructor right-hand side
-- building the source-declared single-int constructor over the
-- unboxed int binder itself, never a stale binder.
checkBranchBox :: AstDoc -> AstBinder -> AstRhs -> Either String AstIdent
checkBranchBox doc intBind boxRhs = case boxRhs of
  AstConRhs _ con [AstVar intUse] _
    | intUse == binderIdent intBind -> case
        [() | AstConstructor decl _ _ 1 (FieldReps [AstRep "int"]) <- astConstructors doc, decl == con] of
        [_] -> Right con
        _ -> Left (family ++ " branch box constructor is not a source-declared single-int constructor")
    | otherwise -> Left (family ++ " branch box does not wrap the unboxed int")
  _ -> Left (family ++ " branch box is not a constructor right-hand side")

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

-- | The @infos@ index of the owned action worker: a function
-- placement row with a valid label and exactly the one source
-- void formal. The worker result representation is sibling-owned
-- and never constrains the caller.
workerRowLabel :: ModuleRequest -> LM.Identity -> Either String Int
workerRowLabel req key = do
  unless (key `elem` mrInventory req)
    (Left (family ++ " action worker is not covered by the request inventory"))
  case [row | row <- mrBindings req, mbId row == key] of
    [row] -> do
      unless (mbKind row == LM.KindFunction)
        (Left (family ++ " action worker placement is not a function"))
      case mbLabel row of
        Just l | 0 <= l && l <= 2147483647 -> case mbArity row of
          Just 1 -> Right (fromInteger l)
          _ -> Left (family ++ " action worker placement arity is not the single void formal")
        _ -> Left (family ++ " action worker has no valid label")
    [] -> Left (family ++ " request has no action worker placement row")
    _ -> Left (family ++ " request has duplicate action worker placement rows")

-- ------------------------------------------------- RTS triples

-- | The exact runtime triples this lowering emits. The two effects
-- are the proposed STM admissions the parent wires through the
-- shared validator (each verified against its @jvm\/rts@ source);
-- the @Pap@ descriptor triple is already admitted. No other runtime
-- reference is emitted.
--
-- @AtomicallyFrame.push@ (@AtomicallyFrame.java@: atomic @(1,3)@
-- reserve, installs a fresh transaction, caller enters the action).
atomicallyPushTriple :: (String, String, String)
atomicallyPushTriple =
  ("ghcjvm.rts.AtomicallyFrame", "push"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")

-- | @Stm.enterNullaryAction@ (@Stm.java@: void-step entry of a
-- 1-void @Pap@ through @Apply.applyVoid@).
enterNullaryTriple :: (String, String, String)
enterNullaryTriple =
  ("ghcjvm.rts.Stm", "enterNullaryAction"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | The two proposed STM admissions this spine emits (a subset of
-- the sibling 'ModuleStmAppLower.proposedStmAppAdmissions' values,
-- pinned here byte-for-byte).
proposedStmEntrySeqBypassAdmissions :: [(String, String, String)]
proposedStmEntrySeqBypassAdmissions =
  [ atomicallyPushTriple
  , enterNullaryTriple
  ]

-- ------------------------------------------------- method infos

-- | The resume claims the request carries: the force @CaseResume@
-- at @entryLabel+1@ with one incoming ref (the atomically result box
-- in @r[0]@) and zero saved refs, and the terminal @CaseResume@ at
-- @entryLabel+2@ with one incoming ref (the forced value in @r[0]@)
-- and zero saved refs (the bypass closes over nothing).
bypassResumes :: Integer -> [CaseResume]
bypassResumes entryLabel =
  [ CaseResume (entryLabel + 1) 1 0
  , CaseResume (entryLabel + 2) 1 0
  ]

-- | The entry @Function@ row plus the two resume @ReturnPoint@ rows
-- the parent files. The resume derivation matches the collection
-- rule for @CaseResume@ rows byte-for-byte (arity @1@, @0W1R@
-- incoming, @0W0R@ saved).
bypassMethodInfos :: Integer -> [MethodInfo]
bypassMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 1 0 0 0 0 False
  , MethodInfo (fromInteger (entryLabel + 1)) ReturnPoint ("b" ++ show (entryLabel + 1)) 1 0 1 0 0 False
  , MethodInfo (fromInteger (entryLabel + 2)) ReturnPoint ("b" ++ show (entryLabel + 2)) 1 0 1 0 0 False
  ]

-- | The sibling-owned resume @ReturnPoint@ row alone (the row the
-- entry method must not double-file, mirroring the sat private-row
-- rule).
bypassResumeInfos :: Integer -> [MethodInfo]
bypassResumeInfos entryLabel = drop 1 (bypassMethodInfos entryLabel)

-- | The operand reference the producer covers: the action worker
-- alone (no con-static initial value — the bypass allocates no
-- @TVar@).
bypassOperandRefs :: BypassShape -> Maybe [LM.Identity]
bypassOperandRefs shape = Just [bsWorkerKey shape]

-- ------------------------------------------------- lowering prelude

-- | The re-derived source proof with all request placement metadata:
-- the shape, the entry, force and terminal labels and the worker
-- @infos@ index. Every lowering entry point runs this prelude, so a
-- forged alternative refuses before any method is minted.
bypassPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (BypassShape, Int, Int, Int, Int)
bypassPrelude doc req alt = do
  unless (isCaseAlt alt)
    (Left (family ++ " application alternative is not a case-resume body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- bypassDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  let resume = label + 1
      terminal = label + 2
  unless (toInteger terminal <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == bypassResumes (toInteger label))
    (Left (family ++ " body alternative resumes disagree with the retry-bypass protocol"))
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["int"]
      && rbaRefs alt == [bsWorkerKey shape]
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == bsEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkEntryRow alt entryRow shape
  workerLabel <- workerRowLabel req (bsWorkerKey shape)
  unless (workerLabel `notElem` [resume, terminal])
    (Left (family ++ " action worker label collides with the resume placement"))
  Right (shape, label, resume, terminal, workerLabel)
  where
    checkEntryRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["int"]
          && mbRefs row == [bsWorkerKey shape_] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its void-formal source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Slot plan, shared by the entry method: 0 module, 1 fiber, 2
-- unused (the transact-then-observe lane keeps its runtime @TVar#@
-- here; the bypass saves nothing), 3-5 the @Pap@ env scratch
-- arrays, 6 the action @Pap@.
wordsSlot, refsSlot, tagsSlot, actionSlot :: Int
wordsSlot = 3
refsSlot = 4
tagsSlot = 5
actionSlot = 6

-- | Slot plan, shared by the resume method: 4 the unboxed result
-- int. The box itself rides the stack from @r[0]@, never a local.
wordSlot :: Int
wordSlot = 4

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

-- | Lower the entry method @b\<E\>@: the action @Pap@ through the
-- existing capture interface (empty environment — the worker closes
-- over nothing), the explicit reserve plus the resume-point install
-- on the Haskell stack, the @AtomicallyFrame.push@ through the
-- boolean failure branch, and the @Stm.enterNullaryAction@ entry of
-- the action. No continuation runs here: on normal return the frame
-- commits and the resume method continues.
lowerStmEntrySeqBypassEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqBypassEntry doc req alt = do
  (shape, label, resume, _, workerLabel) <- bypassPrelude doc req alt
  let owner = ownerOf doc
      resLabel = "b" ++ show label ++ "res"
      okLabel = "b" ++ show label ++ "ok"
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      site = SatCaptureSite
        (loadInfo owner workerLabel
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
             ])
        (loadInfo owner workerLabel)
        wordsSlot refsSlot tagsSlot actionSlot 7
  captureOps <- case satCaptureOps (SatCapture (bsWorker shape) [] [] 1) [] site of
    Right ops -> Right ops
    Left why -> Left (family ++ " action capture disagrees with source: " ++ why)
  let (pushOwner, pushName, pushDesc) = atomicallyPushTriple
      (enterOwner, enterName, enterDesc) = enterNullaryTriple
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
           , FInvokeStatic pushOwner pushName pushDesc
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1, FLoadRef actionSlot
           , FInvokeStatic enterOwner enterName enterDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (bsEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

-- | Lower the force resume @b\<R\>@: pop the frame point, install
-- the terminal resume, stage the atomically result box from @r[0]@
-- (array,index,value — the canonical @storeRef0 bankRef0@ window)
-- and ENTER it through the existing explicit case ENTER\/resume
-- protocol. The box is never cast here: the terminal unboxes only
-- after this entry returns the forced WHNF value. Reserve budget
-- @(0,1)@: no pushed saves, plus the pushed resume @Info@. There is
-- no @TVar#@ to save: the bypass closes over nothing.
lowerStmEntrySeqBypassForce :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqBypassForce doc req alt = do
  (shape, _, resume, terminal, _) <- bypassPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo resume ReturnPoint ("b" ++ show resume) 1 0 1 0 0 False
      code = [FLabel ("b" ++ show resume)]
        ++ [ FLoadRef 1
           , FLdcInt 0
           , FLdcInt 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
           , FIfNe ("b" ++ show resume ++ "ok")
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel ("b" ++ show resume ++ "ok")
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
           , FPop
           , FLoadRef 1
           , FLoadRef 0
           , FGetField owner "infos" "[Lghcjvm/rts/Info;"
           , FLdcInt terminal
           , FArrayLoad
           , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FArrayLoad
           , FArrayStore
           , FLdcInt 1
           , FIReturn
           ]
  Right (FinishedMethod
    (bsEntry shape)
    owner
    ("b" ++ show resume) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

-- | Lower the terminal resume @b\<F\>@: pop the frame point, unbox
-- the forced atomically result (WHNF: the force entry returned it)
-- through the existing @Con$W1@ fragment, publish the word into
-- @Fiber.w[0]@ and return the dispatcher status @Abi.RETURN@ (2). No
-- reserve: the terminal pushes nothing and enters nothing.
lowerStmEntrySeqBypassTerminal :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqBypassTerminal doc req alt = do
  (shape, _, _, terminal, _) <- bypassPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo terminal ReturnPoint ("b" ++ show terminal) 1 0 1 0 0 False
      code = [FLabel ("b" ++ show terminal)]
        ++ [ FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
           , FPop
           ]
        ++ bankRef 0
        ++ [ FCheckCast "ghcjvm.rts.Con$W1"
           , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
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
    (bsEntry shape)
    owner
    ("b" ++ show terminal) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

-- | Lower the whole spine: the entry method plus the two resume
-- methods, in label order, under the shared entry binding.
lowerStmEntrySeqBypassMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerStmEntrySeqBypassMethods doc req alt = do
  entry <- lowerStmEntrySeqBypassEntry doc req alt
  force <- lowerStmEntrySeqBypassForce doc req alt
  terminal <- lowerStmEntrySeqBypassTerminal doc req alt
  Right [entry, force, terminal]

-- | Assembly re-derivation: re-lower the bound entry through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqBypassJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkStmEntrySeqBypassJoin doc req alt supplied = do
  fresh <- lowerStmEntrySeqBypassMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied methods disagree with the re-derived methods"))

-- ------------------------------------------------- branch method set

-- | The resume claim the request carries for a retry-bypass branch:
-- the word-result @CaseResume@ at @entryLabel+1@ with no incoming
-- refs, no saved refs and one result word (the worker's unboxed int
-- in @w[0]@). The collection resume rule derives its row from this
-- claim exactly like the sibling word-call resume.
bypassBranchResumes :: Integer -> [CaseResume]
bypassBranchResumes entryLabel =
  [ CaseWordResultResume (entryLabel + 1) 0 0 1
  ]

-- | The branch entry @Function@ row plus the single word-result
-- resume @ReturnPoint@ row the parent files. The resume derivation
-- matches the collection rule for @CaseWordResultResume@ rows
-- byte-for-byte (arity @1@, @1W0R@ incoming, @0W0R@ saved).
bypassBranchMethodInfos :: Integer -> [MethodInfo]
bypassBranchMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 1 0 0 0 0 False
  , MethodInfo (fromInteger (entryLabel + 1)) ReturnPoint ("b" ++ show (entryLabel + 1)) 1 1 0 0 0 False
  ]

-- | The sibling-owned resume @ReturnPoint@ row alone (the row the
-- branch entry method must not double-file, mirroring the sat
-- private-row rule).
bypassBranchResumeInfos :: Integer -> [MethodInfo]
bypassBranchResumeInfos entryLabel = drop 1 (bypassBranchMethodInfos entryLabel)

-- | The operand reference the producer covers: the applied unboxed
-- worker alone (no con-static initial value — the branch allocates
-- no @TVar@; the box constructor resolves through the request
-- constructor table, never a static).
bypassBranchOperandRefs :: BypassBranchShape -> Maybe [LM.Identity]
bypassBranchOperandRefs shape = Just [bbWorkerKey shape]

-- | The document tycon table must uniquely bind the proven box
-- constructor to tag 1 and nothing else, following the sibling
-- constructor-let protocol: the lowering resolves a request-table
-- constructor index, so the source declaration must agree with the
-- full tycon binding, never with a bare constructor name. The check
-- is document-relative (it names the shape's proven constructor),
-- so the pinned production request row and the document proof meet
-- at lowering.
checkBranchIntTycon :: AstDoc -> BypassBranchShape -> Either String ()
checkBranchIntTycon doc shape = do
  let boxCon = bbBoxCon shape
      claims = [(ident_, tags)
        | AstTycon ident_ tags <- astTycons doc
        , boxCon `elem` map fst tags]
  case claims of
    [(_, [(con, 1)])] | con == boxCon -> Right ()
    _ -> Left (family ++ " branch box tycon does not uniquely bind the box constructor")

-- | The request-table index of the source @I#@ descriptor: the
-- unique row carrying the full @I#@ identity with tag 1 and one
-- @int@ field. Anything else — missing, duplicated, conflicting,
-- or misshapen — refuses before any method is minted.
branchCtorIndex :: ModuleRequest -> Either String Int
branchCtorIndex req = do
  let want = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing
  case [(index, LM.ctorTag row, LM.ctorFieldReps row)
        | (index, row) <- zip [0..] (mrConstructors req), LM.ctorId row == want] of
    [(index, 1, ["int"])] | index <= 2147483647 -> Right index
    [(_, _, _)] -> Left (family ++ " branch request I# descriptor disagrees with the source layout")
    [] -> Left (family ++ " branch request lacks the source I# descriptor")
    _ -> Left (family ++ " branch request I# descriptor is ambiguous")

-- | The re-derived source proof with all request placement metadata
-- for a retry-bypass branch value: the shape, the entry and resume
-- labels, the worker @infos@ index and the @I#@ constructor-table
-- index. Every branch lowering entry point runs this prelude, so a
-- forged alternative refuses before any method is minted.
branchPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (BypassBranchShape, Int, Int, Int, Int)
branchPrelude doc req alt = do
  unless (isCaseAlt alt)
    (Left (family ++ " branch application alternative is not a case-resume body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " branch request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- bypassBranchDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  let resume = label + 1
  unless (toInteger resume <= 2147483647)
    (Left (family ++ " branch resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == bypassBranchResumes (toInteger label))
    (Left (family ++ " branch body alternative resumes disagree with the retry-bypass branch protocol"))
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == [bbWorkerKey shape]
      && null (rbaCaptures alt))
    (Left (family ++ " branch body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == bbEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " branch request has no binding placement row")
    _ -> Left (family ++ " branch request has duplicate binding placement rows")
  checkBranchEntryRow alt entryRow shape
  workerLabel <- workerRowLabel req (bbWorkerKey shape)
  unless (workerLabel /= resume)
    (Left (family ++ " branch worker label collides with the resume placement"))
  checkBranchIntTycon doc shape
  ctorIndex <- branchCtorIndex req
  Right (shape, label, resume, workerLabel, ctorIndex)
  where
    checkBranchEntryRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [bbWorkerKey shape_] && mbBody row == Nothing)
        (Left (family ++ " branch binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " branch body metadata disagrees with its void-formal source closure"))
        Nothing -> Left (family ++ " branch binding placement lacks body metadata")

-- | The generic void-argument runtime transfer the branch entry
-- uses to run the applied unboxed worker: @Apply.applyVoid@ takes
-- the 1-void @Pap@ and delivers the worker's unboxed int into the
-- word bank for the resume. (The STM-only
-- @Stm.enterNullaryAction@ admits no pure worker: it faults outside
-- STM actions, so the branch enters through the generic transfer it
-- pins here.) The triple is already admitted; the seam files no new
-- static.
applyVoidTriple :: (String, String, String)
applyVoidTriple =
  ("ghcjvm.rts.Apply", "applyVoid"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | Slot plan, shared by the branch resume method: 2 the unboxed
-- result int staged from @w[0]@, 4 the allocated @I#@ box. The box
-- itself never waits in a local.
branchWordSlot, branchBoxSlot :: Int
branchWordSlot = 2
branchBoxSlot = 4

-- | Lower the branch entry method @b\<E\>@: the worker @Pap@
-- through the existing capture interface (empty environment — the
-- worker closes over nothing), the explicit reserve plus the resume
-- point install on the Haskell stack, and the generic
-- @Apply.applyVoid@ entry of the worker. No continuation runs here:
-- on normal return the resume reboxes the delivered word.
lowerBypassBranchEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerBypassBranchEntry doc req alt = do
  (shape, label, resume, workerLabel, _) <- branchPrelude doc req alt
  let owner = ownerOf doc
      resLabel = "b" ++ show label ++ "res"
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      site = SatCaptureSite
        (loadInfo owner workerLabel
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
             ])
        (loadInfo owner workerLabel)
        wordsSlot refsSlot tagsSlot actionSlot 7
  captureOps <- case satCaptureOps (SatCapture (bbWorker shape) [] [] 1) [] site of
    Right ops -> Right ops
    Left why -> Left (family ++ " branch worker capture disagrees with source: " ++ why)
  let (applyOwner, applyName, applyDesc) = applyVoidTriple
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
           , FInvokeStatic applyOwner applyName applyDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (bbEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

-- | Lower the branch resume @b\<R\>@: discard the return point,
-- stage the worker's unboxed int from @w[0]@, allocate the
-- source-proven @I#@ cell with the exact 16-byte charge after
-- success, root it in @Fiber.r[0]@ as the @MkSolo#@ terminal value,
-- and return status 1 (the dispatcher maps a @Con@ target to
-- @RETURN@, so the fresh box returns without entering). Reserve
-- budget @(0,0)@: no pushed saves, and the resume pushes nothing.
-- The resume never casts: the staged value is the worker's
-- delivered word, never a lifted box.
lowerBypassBranchResume :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerBypassBranchResume doc req alt = do
  (shape, _, resume, _, ctorIndex) <- branchPrelude doc req alt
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
           , FStoreWord branchWordSlot
           , FNew "ghcjvm.rts.Con$W1", FDup
           , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
           , FLdcInt ctorIndex, FArrayLoad
           , FLoadWord branchWordSlot
           , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
           , FLoadRef 1, FLdcLong 16
           , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
               "(Lghcjvm/rts/Fiber;J)V"
           , FStoreRef branchBoxSlot
           , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0, FLoadRef branchBoxSlot, FArrayStore
           , FLdcInt 1
           , FIReturn
           ]
  Right (FinishedMethod
    (bbEntry shape)
    owner
    ("b" ++ show resume) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 5 [info] code)

-- | Lower the whole branch spine: the entry method plus the single
-- word-result resume method, in label order, under the shared
-- branch binding.
lowerBypassBranchMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerBypassBranchMethods doc req alt = do
  entry <- lowerBypassBranchEntry doc req alt
  resume <- lowerBypassBranchResume doc req alt
  Right [entry, resume]

-- | Assembly re-derivation: re-lower the bound branch through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqBypassBranchJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkStmEntrySeqBypassBranchJoin doc req alt supplied = do
  fresh <- lowerBypassBranchMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " branch supplied methods disagree with the re-derived methods"))
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

1. Produce dispatch (native-hs\/plan\/ModuleProduce.hs, guard
chain beside the entrySeqShape line; import ModuleStmEntrySeqBypass
(bypassShape, bypassFacts, bypassOperandRefs, bypassResumes)):

      else if bypassShape doc ident then assembleBypassAlt ident entryGlobal blockGlobals

   Assembler (beside assembleEntrySeqAlt; placement owns three
   contiguous labels, the entry plus its two resumes):

    assembleBypassAlt ident_ label labels = do
      unless (labels == [label, label + 1, label + 2]) (Left "STM retry-bypass placement needs the entry plus its two resume labels")
      shape <- case bypassFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM retry-bypass placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case bypassOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM retry-bypass operands are not top-level values: " ++ LM.identityKey ident_)
      let binding = ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["int"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info") ["void"] [] Nothing))
          alt = RefCaseBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["int"]
            (bypassResumes (toInteger label))
      pure (ident_, binding, Nothing, Just alt)

   The guard must sit beside the entry-seq guard, before the
   summarizeStmAppDiagnosis refusal fallthrough and before the
   caseShape fallthrough.

2. Collection (native-hs\/plan\/ModuleCollection.hs): the
resume claim rows for bypass alternatives derive from
'bodyAltResumes' exactly like entry-seq REF-case resumes (the
existing 'claims ++ schedPrivs == expected' check gains a bypass
alternative: expected claims are the entry info plus
'bypassResumeInfos' for the proven shape — two @CaseResume@ rows
(@R@: 1 incoming ref, 0 saved; @F@: 1 incoming ref, 0 saved) — and
all three supplied methods join under the one binding through
'checkStmEntrySeqBypassJoin'). The entry method must not double-file
the resume rows: its infos carry only the entry row. The worker
label must avoid both resume labels.

3. Validator (native-hs\/plan\/FinishedMethod.hs; Root
review): admit exactly 'proposedStmEntrySeqBypassAdmissions' into
admittedStatics (no new triple: the force emits no @Apply@ static —
a raw @r[0]@-stage plus @Abi.ENTER@ return for the dispatcher loop),
and extend checkFrameDiscipline with the bypass entry role
(explicit reserve plus resume pushInfo plus boolean-push application
static with the IfNe\/reserveFailed branch plus
Stm.enterNullaryAction, no raw pushes or pops, no TVar save) and the
bypass force role (reserveCurrentSegment (0,1), popInfo-equivalent
popR-plus-pop, no saved pops, one resume pushInfo, @r[0]@ stage,
@Abi.ENTER@ return, no cast) plus the bypass terminal role
(popInfo-equivalent popR-plus-pop, no saved pops, no pushes,
exactly one @Con$W1@ unbox, word publish plus RETURN status).

4. Makefile (beside native-stm-entry-seq-lower-check-build): an
exact -i closure build of
native-hs\/plan\/ModuleStmEntrySeqBypassCheck.hs with its own
owned obj\/dumps (pure legs, no tools needed).

BRANCH SEAM (this module's 'lowerBypassBranchMethods' family; the
parent applies it to shared files; this module applies nothing
itself). The branch carries no new runtime triple
(@Apply.applyVoid@, @Pap.descriptor@\/@Pap@ init, @Con$W1@ init,
@AllocationCharge.chargeAfterSuccess@ are all admitted), so the
validator needs no new admission and no new role: the entry passes
the generic reserve-before-push entry role and the resume passes
the generic pop\/no-cast resume window exactly like the sibling
word-call resume.

1. Produce dispatch (native-hs\/plan\/ModuleProduce.hs:
skeleton row count\/label pin beside the entrySeqShape line, guard
plus assembler beside assembleEntrySeqAlt; import
ModuleStmEntrySeqBypass (bypassBranchShape, bypassBranchFacts,
bypassBranchOperandRefs, bypassBranchResumes)):

      else if bypassBranchShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])

   Assembler (placement owns two contiguous labels, the entry plus
   its one word-result resume; no private rows — the box is the
   inline constructor RHS the 'bypassBranchDiagnosis' proof pins):

    assembleBypassBranchAlt ident_ label labels = do
      unless (labels == [label, label + 1]) (Left "STM retry-bypass branch placement needs the entry plus its one resume label")
      shape <- case bypassBranchFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM retry-bypass branch placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case bypassBranchOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM retry-bypass branch operands are not top-level values: " ++ LM.identityKey ident_)
      let binding = ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info") ["void"] [] Nothing))
          alt = RefCaseBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["lifted"]
            (bypassBranchResumes (toInteger label))
      pure (ident_, binding, Nothing, Just alt)

   Both the skeleton pin and the guard sit beside their entry-seq
   counterparts, before the summarizeStmAppDiagnosis refusal
   fallthrough and before the caseShape fallthrough.

2. Collection (native-hs\/plan\/ModuleCollection.hs): the
resume claim row for branch alternatives derives from
'bodyAltResumes' exactly like entry-seq REF-case resumes (the
existing 'claims ++ schedPrivs == expected' check gains a branch
alternative: expected claims are the entry info plus
'bypassBranchResumeInfos' for the proven shape — one
@CaseWordResultResume@ row (@R@: 1 incoming word, 0 saved) — and
both supplied methods join under the one binding through
'checkStmEntrySeqBypassBranchJoin'). The entry method must not
double-file the resume row: its infos carry only the entry row.
The worker label must avoid the resume label.

3. Envelope (native-hs\/plan\/ModuleEnvelope.hs): the branch
lane guard plus join gate beside the entry-seq guards
('lowerBypassBranchMethods' in the library lane and in the
assembly re-derivation lane, 'checkStmEntrySeqBypassBranchJoin'
in 'joinBypassBranch' beside 'joinEntrySeq'). The branch guard is
disjoint from the entry-seq guard by discriminator
('bypassBranchShape' versus 'entrySeqShape') and from the
word-call guard by placement (function entry versus CAF).
-}
