-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Whole-entry STM sequencing spine for the transact-then-observe
-- family (@$wentrySuccess@, @$wentryHandlerDiscards@,
-- @$wentryHandlerWrites@ in the captured @CatchStmEntry@ frontend
-- output, doc SHA @00f3bcc630685bbb3d42604c818f23c13832781f44d617afa0de25c290b2f248@).
--
-- SOURCE ONLY: this module recognizes exact 'Jstg.Ast' shapes and mints
-- complete methods through the EXISTING native scheduling\/case\/capture
-- machinery. It performs no producer\/collection\/envelope\/validator
-- edits (see the seam proposal below, which the parent applies), never
-- invents RTS APIs, and never weakens an existing refusal.
--
-- The proven spine, re-derived field-for-field from the document:
--
-- * the entry body itself is the outer @newTVar#@ case (unlifted
--   scrutinee, @MkSolo#@ alternative binding the unlifted @TVar#@
--   local; the initial value is an owned con-static);
-- * one non-recursive @let@ binds the atomically action sat whose
--   body is the DIRECT saturated application of an owned two-formal
--   worker (@TVar#@ formal plus the erased void formal) to the @TVar#@
--   binder and the void token;
-- * one @atomically#@ case scrutinee on the sat binder (lifted
--   scrutinee, @MkSolo#@ alternative), whose box is unboxed through
--   the source-declared single-int constructor;
-- * one @readTVarIO#@ case scrutinee on the same @TVar#@ binder
--   (lifted scrutinee, @MkSolo#@ alternative), unboxed through the
--   SAME single-int constructor (equality required, never assumed);
-- * the arithmetic tail @case *# [r, lit] of m -> case +# [m, c] of
--   s -> MkSolo# [s]@ with the literal carried from source into the
--   emitted code; each arithmetic case scrutinizes @PrimAlt Int@
--   with exactly one @DefaultAlt@ alternative binding nothing — the
--   int result rides the case binder (@m@, then @s@) — and the
--   terminal is @MkSolo#@ applied to the @+#@ case binder;
-- * the entry publishes the final word into @Fiber.w[0]@ and returns
--   the dispatcher status @Abi.RETURN@ (2).
--
-- Lifted\/unlifted discipline (the @entrySuccess@ fix): the entry
-- binder is declared lifted and the entry result rides the int word
-- lane, while the @newTVar#@ scrutinee result is unlifted. The two
-- are validated independently: the scrutinee must spell
-- @[unlifted]@ on its own (the entry declaration is never
-- substituted onto it), and the entry result must spell @[int]@.
--
-- Explicit-stack discipline: no live Haskell value waits out an RTS
-- enter call in a Java local. The entry method builds the action
-- @Pap@ (through the existing 'satCaptureOps' cloning constructor),
-- reserves, saves the @TVar#@ on the Haskell stack, installs the
-- resume point, pushes the @AtomicallyFrame@, and enters the action.
-- The atomically result box is forced AFTER commit (as the source
-- @case@ on the @atomically#@ result is outside the transaction, not
-- inside STM): the resume chain forces each lifted box through the
-- existing explicit case ENTER\/resume protocol before unboxing it.
-- Lifted @Int@ can be a @Thunk@ — worker arity and return reps alone
-- never prove HNF, and no worker body is inspected — so the resume
-- never casts an unforced box: @R@ saves the @TVar#@ across the atom
-- force, @F1@ unboxes the forced atom word, saves it with the @TVar#@
-- across the read force, and @F2@ unboxes the forced read word and
-- runs the arithmetic and the word publish straight through (none of
-- those suspends). A retry park keeps the Haskell-stack saves below
-- the re-pushed @AtomicallyFrame@, so wake resumes through RTS-side
-- @AtomicallyResume@ with the saves intact.
--
-- Method set: exactly four methods under the shared entry binding,
-- the entry (@b\<E\>@, @Function@), the force-atom resume (@b\<R\>@
-- with @R = E+1@, @ReturnPoint@, one incoming ref, one saved ref),
-- the force-read resume (@b\<F1\>@ with @F1 = E+2@, @ReturnPoint@,
-- one incoming ref, one saved ref), and the terminal resume
-- (@b\<F2\>@ with @F2 = E+3@, @ReturnPoint@, one incoming ref, one
-- saved ref plus one saved word). The collection join expects all
-- four methods under the one binding.
--
-- The arithmetic tail is capture-evidenced (helper SHA @00f3bcc6@):
-- @PrimAlt Int@ with exactly one @DefaultAlt@ alternative binding
-- nothing, the int result on the case binder, and the terminal
-- @MkSolo#@ wrap applied to the @+#@ case binder (the frontend's
-- value convention for terminal unboxed ints, mirroring the proven
-- write-value worker tail). Every other shape point reuses a
-- directly evidenced convention.
module ModuleStmEntrySeq
  ( EntrySeqShape (..)
  , entrySeqShape
  , entrySeqFacts
  , entrySeqDiagnosis
  , entrySeqOperandRefs
  , entrySeqResumes
  , entrySeqMethodInfos
  , entrySeqResumeInfos
  , proposedStmEntrySeqAdmissions
  , lowerStmEntrySeqMethods
  , lowerStmEntrySeqEntry
  , lowerStmEntrySeqForceAtom
  , lowerStmEntrySeqForceRead
  , lowerStmEntrySeqTerminal
  , checkStmEntrySeqJoin
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Text.Read (readMaybe)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt, DefaultAlt)
  , AstAltType (MultiAlt, AlgAlt, PrimAlt)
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
family = "stm entry-seq"

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted global void operand. Same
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
-- global @void#@ or the entry's own erased void formal. Both spell
-- the same token (the precedent the sibling write-sequence lane
-- follows for scrutinee tokens).
isEntryVoid :: AstIdent -> AstBinder -> Bool
isEntryVoid tok entryFormal =
  tok == voidGlobal || tok == binderIdent entryFormal

-- | The void token at the sat application: the erased global @void#@
-- or the sat's own erased void formal.
isSatVoid :: AstIdent -> AstBinder -> Bool
isSatVoid tok satFormal =
  tok == voidGlobal || tok == binderIdent satFormal

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). The name collectors below
-- accumulate through a difference list instead of left-nested '(++)'
-- appends, so each body is traversed once; 'primCounts' fuses the
-- per-primop 'countPrim' traversals into one frequency 'Map' shared
-- by every probe of that body. Emission order and refusal behavior
-- are unchanged.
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

-- | Facts for one transact-then-observe entry: the entry, the owned
-- worker applied in the action sat, the owned con-static initial
-- value, the runtime @TVar#@ binder, the action sat binder, the two
-- unboxed result ints, the source-carried multiply literal, the final
-- sum binder, and the shared single-int box constructor.
data EntrySeqShape = EntrySeqShape
  { esEntry :: LM.Identity
  , esWorker :: AstIdent
  , esWorkerKey :: LM.Identity
  , esInitial :: AstIdent
  , esInitialKey :: LM.Identity
  , esTv :: AstIdent
  , esSat :: AstIdent
  , esAtomInt :: AstIdent
  , esReadInt :: AstIdent
  , esMulLit :: Integer
  , esSum :: AstIdent
  , esBoxCon :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a transact-then-observe entry by its full inventory
-- identity. Generated names play no role.
entrySeqShape :: AstDoc -> LM.Identity -> Bool
entrySeqShape doc wanted =
  either (const False) (const True) (entrySeqDiagnosis doc wanted)

-- | Total recognition over 'entrySeqDiagnosis'.
entrySeqFacts :: AstDoc -> LM.Identity -> Maybe EntrySeqShape
entrySeqFacts doc wanted =
  either (const Nothing) Just (entrySeqDiagnosis doc wanted)

-- | Diagnose one identity against the transact-then-observe family:
-- 'Right' carries the entry, worker, initial-value, binder and
-- literal facts; 'Left' names the first source deviation.
entrySeqDiagnosis :: AstDoc -> LM.Identity -> Either String EntrySeqShape
entrySeqDiagnosis doc wanted = do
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
      unless (aaaHasNewTVarOuter atomShape
          && aaaHasReadTVarIO atomShape
          && aaaHasIntArith atomShape)
        (Left (family ++ " entry is not the transact-then-observe family"))
      (initIdent, initKey, tvBind, satCont) <- checkNewTVarOuter doc body entryFormal
      (satBind, workerIdent, satContInner) <-
        checkActionSat satCont (aaaAction atomShape) tvBind
      workerKey <- checkWorker doc workerIdent
      (atomBox, atomCont) <-
        checkAtomicallyCase satContInner satBind entryFormal
      (boxCon, atomInt, readCont) <- checkIntUnbox doc atomCont atomBox
        "atomically result unbox does not case the atomically box"
      (_readBox, readInt, arithCont) <-
        checkReadTVarIOCase doc readCont tvBind entryFormal boxCon
      -- See Note [B3 Native Plan Stm Perf]: one frequency index per
      -- body serves all four probes instead of four traversals.
      let primIx = primCounts body
          countPrimIx name = Map.findWithDefault 0 name primIx
      unless (countPrimIx "newTVar#" == 1)
        (Left (family ++ " entry does not bind exactly one newTVar site"))
      unless (countPrimIx "readTVarIO#" == 1)
        (Left (family ++ " entry does not bind exactly one readTVarIO site"))
      unless (countPrimIx "*#" == 1)
        (Left (family ++ " entry does not bind exactly one multiply site"))
      unless (countPrimIx "+#" == 1)
        (Left (family ++ " entry does not bind exactly one add site"))
      (mulLit, mulBind, sumCont) <- checkMulCase arithCont atomInt
      sumBind <- checkPlusCase sumCont mulBind readInt
      Right (EntrySeqShape wanted workerIdent workerKey initIdent initKey
        tvBind (binderIdent satBind) atomInt readInt mulLit sumBind boxCon)

-- | The outer @newTVar#@ case: the entry body itself cases on the
-- unlifted @newTVar#@ scrutinee over an owned con-static initial
-- value, binding the unlifted @TVar#@ local through the @MkSolo#@
-- alternative. The declared lifted entry result is never substituted
-- onto the scrutinee: the scrutinee must spell @[unlifted]@ on its
-- own.
checkNewTVarOuter :: AstDoc -> AstExpr -> AstBinder
  -> Either String (AstIdent, LM.Identity, AstIdent, AstExpr)
checkNewTVarOuter doc body entryFormal = case body of
  AstCase (AstOp (PrimOp "newTVar#") [AstVar initA, AstVar tokA] [AstRep "unlifted"] _)
      dsBind (MultiAlt 1) [AstAlt (DataAlt altC) [tvBind] cont] -> do
    unless (altC == mkSoloCon)
      (Left (family ++ " newTVar alternative does not case on MkSolo#"))
    unless (binderReps dsBind == [AstRep "unlifted"] && validLocal (binderIdent dsBind))
      (Left (family ++ " newTVar case binder is not one unlifted local"))
    unless (binderReps tvBind == [AstRep "unlifted"] && validLocal (binderIdent tvBind))
      (Left (family ++ " newTVar binder is not one unlifted local"))
    unless (isEntryVoid tokA entryFormal)
      (Left (family ++ " newTVar void token is not the erased void token"))
    initKey <- case bindingIdentity initA of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " newTVar initial value is outside the source module"))
        Right key
      Nothing -> Left (family ++ " newTVar initial value is not an owned static")
    Right (initA, initKey, binderIdent tvBind, cont)
  AstCase (AstOp (PrimOp name) _ _ _) _ _ _ ->
    Left (family ++ " outer scrutinee names a different primop: " ++ name)
  AstCase _ _ _ _ ->
    Left (family ++ " outer scrutinee is not the newTVar primop application")
  _ -> Left (family ++ " entry body is not the outer newTVar case")

-- | The action sat: exactly one non-recursive @let@ in the outer
-- continuation whose binder is the proven @atomically#@ action
-- operand, closing over exactly the runtime @TVar#@ binder and
-- directly applying the owned worker to the @TVar#@ and the void
-- token.
checkActionSat :: AstExpr -> AstIdent -> AstIdent
  -> Either String (AstBinder, AstIdent, AstExpr)
checkActionSat cont actionWant tvBind = case findSatLets actionWant cont of
  [(satBinder, satRhs, satCont)] -> do
    unless (binderReps satBinder == [AstRep "lifted"] && validLocal (binderIdent satBinder))
      (Left (family ++ " action sat binder is not one lifted local"))
    case satRhs of
      AstClosure "reentrant" _ free [satFormal] (AstApp worker [AstVar tvUse, AstVar tokUse]) (Just [AstRep "lifted"]) _ -> do
        unless (free == [tvBind])
          (Left (family ++ " action sat does not close over exactly the TVar binder"))
        unless (isVoidFormal satFormal)
          (Left (family ++ " action sat does not take exactly one erased void formal"))
        unless (tvUse == tvBind)
          (Left (family ++ " action sat does not apply the TVar binder"))
        unless (isSatVoid tokUse satFormal)
          (Left (family ++ " action sat void token is not the erased void token"))
        Right (satBinder, worker, satCont)
      AstClosure{} ->
        Left (family ++ " action sat body is not the direct worker application")
      AstConRhs _ _ _ _ ->
        Left (family ++ " action sat is not a closure")
  [] -> Left (family ++ " atomically action is not a source let sat")
  _ -> Left (family ++ " atomically action sat is not unique in the entry body")

-- | Every non-recursive single-bind @let@ in a subtree whose binder
-- is the wanted action operand, with its right-hand side and
-- in-let continuation.
findSatLets :: AstIdent -> AstExpr -> [(AstBinder, AstRhs, AstExpr)]
findSatLets wanted expr = case expr of
  AstApp _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp _ _ _ _ -> []
  AstTick _ body -> findSatLets wanted body
  AstCase scrut _ _ alts ->
    findSatLets wanted scrut ++ concatMap (findSatAltLets wanted) alts
  AstLet False [AstBind binder rhs] cont
    | binderIdent binder == wanted ->
        [(binder, rhs, cont)] ++ findSatLets wanted cont
    | otherwise ->
        findSatRhsLets wanted rhs ++ findSatLets wanted cont
  AstLet _ binds cont ->
    concatMap (\(AstBind _ rhs) -> findSatRhsLets wanted rhs) binds
      ++ findSatLets wanted cont
  AstLetNoEscape _ binds cont ->
    concatMap (\(AstBind _ rhs) -> findSatRhsLets wanted rhs) binds
      ++ findSatLets wanted cont

findSatAltLets :: AstIdent -> AstAlt -> [(AstBinder, AstRhs, AstExpr)]
findSatAltLets wanted (AstAlt _ _ rhs) = findSatLets wanted rhs

findSatRhsLets :: AstIdent -> AstRhs -> [(AstBinder, AstRhs, AstExpr)]
findSatRhsLets wanted (AstClosure _ _ _ _ body _ _) = findSatLets wanted body
findSatRhsLets _ (AstConRhs _ _ _ _) = []

-- | The applied worker: an owned non-recursive top-level closure of
-- exactly two formals (the @TVar#@ formal plus the erased void
-- formal). The worker body itself stays sibling-owned; the entry
-- only needs its arity and its @infos@ placement.
checkWorker :: AstDoc -> AstIdent -> Either String LM.Identity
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
        [tvFormal, voidFormal] -> do
          unless (binderReps tvFormal == [AstRep "unlifted"] && validLocal (binderIdent tvFormal))
            (Left (family ++ " action worker TVar formal is not one unlifted local"))
          unless (isVoidFormal voidFormal)
            (Left (family ++ " action worker does not take the TVar formal plus one erased void formal"))
          Right key
        _ -> Left (family ++ " action worker does not take exactly two formals")

-- | The @atomically#@ case within the action-sat continuation: the
-- scrutinee applies the proven action sat binder, binding the lifted
-- box through the @MkSolo#@ alternative. Position proves the
-- sequencing: the transaction runs only after the @TVar#@ exists and
-- the action sat closes over it.
checkAtomicallyCase :: AstExpr -> AstBinder -> AstBinder
  -> Either String (AstIdent, AstExpr)
checkAtomicallyCase cont satBinder entryFormal = case findAtomCases cont of
  [one] -> Right one
  [] -> Left (family ++ " atomically case is missing after the action sat")
  _ -> Left (family ++ " atomically case is not unique in the entry body")
  where
    findAtomCases :: AstExpr -> [(AstIdent, AstExpr)]
    findAtomCases expr = case expr of
      AstCase (AstOp (PrimOp "atomically#") [AstVar actUse, AstVar tokUse] [AstRep "lifted"] _)
          dsBind (MultiAlt 1) [AstAlt (DataAlt altC) [boxBind] contRhs]
        | actUse == binderIdent satBinder
        , isEntryVoid tokUse entryFormal
        , altC == mkSoloCon
        , binderReps dsBind == [AstRep "lifted"] && validLocal (binderIdent dsBind)
        , binderReps boxBind == [AstRep "lifted"] && validLocal (binderIdent boxBind) ->
            [(binderIdent boxBind, contRhs)]
      AstCase scrut _ _ alts ->
        findAtomCases scrut ++ concatMap (\(AstAlt _ _ rhs) -> findAtomCases rhs) alts
      AstLet _ binds body ->
        concatMap (\(AstBind _ rhs) -> findAtomRhsCases rhs) binds ++ findAtomCases body
      AstLetNoEscape _ binds body ->
        concatMap (\(AstBind _ rhs) -> findAtomRhsCases rhs) binds ++ findAtomCases body
      AstTick _ body -> findAtomCases body
      _ -> []
    findAtomRhsCases :: AstRhs -> [(AstIdent, AstExpr)]
    findAtomRhsCases (AstClosure _ _ _ _ body _ _) = findAtomCases body
    findAtomRhsCases (AstConRhs _ _ _ _) = []

-- | One single-int unbox: the scrutinee cases the given box binder
-- through the algebraic alternative of the source-declared
-- single-int constructor, binding the int local. Both unbox sites of
-- the spine must name the same constructor: the atomically result
-- and the observed @TVar#@ value share the @Int@ box.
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

-- | The @readTVarIO#@ observe case within the atomically
-- continuation: the scrutinee observes the same @TVar#@ binder, and
-- its box is unboxed through the SAME single-int constructor as the
-- atomically result (equality required, never assumed).
checkReadTVarIOCase :: AstDoc -> AstExpr -> AstIdent -> AstBinder -> AstIdent
  -> Either String (AstIdent, AstIdent, AstExpr)
checkReadTVarIOCase doc cont tvBind entryFormal boxCon = case findReadCases cont of
  [one] -> Right one
  [] -> Left (family ++ " readTVarIO case is missing after the atomically result")
  _ -> Left (family ++ " readTVarIO case is not unique in the entry body")
  where
    findReadCases :: AstExpr -> [(AstIdent, AstIdent, AstExpr)]
    findReadCases expr = case expr of
      AstCase (AstOp (PrimOp "readTVarIO#") [AstVar tvUse, AstVar tokUse] [AstRep "lifted"] _)
          dsBind (MultiAlt 1) [AstAlt (DataAlt altC) [boxBind] contRhs]
        | tvUse == tvBind
        , isEntryVoid tokUse entryFormal
        , altC == mkSoloCon
        , binderReps dsBind == [AstRep "lifted"] && validLocal (binderIdent dsBind)
        , binderReps boxBind == [AstRep "lifted"] && validLocal (binderIdent boxBind) ->
            case checkIntUnbox doc contRhs (binderIdent boxBind)
                   "readTVarIO result unbox does not case the read box" of
              Right (con, intBind, arithCont)
                | con == boxCon -> [(binderIdent boxBind, intBind, arithCont)]
              Right _ -> []
              Left _ -> []
      AstCase scrut _ _ alts ->
        findReadCases scrut ++ concatMap (\(AstAlt _ _ rhs) -> findReadCases rhs) alts
      AstLet _ binds body ->
        concatMap (\(AstBind _ rhs) -> findReadRhsCases rhs) binds ++ findReadCases body
      AstLetNoEscape _ binds body ->
        concatMap (\(AstBind _ rhs) -> findReadRhsCases rhs) binds ++ findReadCases body
      AstTick _ body -> findReadCases body
      _ -> []
    findReadRhsCases :: AstRhs -> [(AstIdent, AstIdent, AstExpr)]
    findReadRhsCases (AstClosure _ _ _ _ body _ _) = findReadCases body
    findReadRhsCases (AstConRhs _ _ _ _) = []

-- | The multiply step: @case *# [r, lit] of m@ with the atomically
-- int as the first operand and a source @Int#@ literal second. The
-- case scrutinizes @PrimAlt Int@ with exactly one @DefaultAlt@
-- alternative binding nothing: the product rides the case binder.
-- A @MultiAlt@\/@MkSolo#@ alternative or any alt binder here is the
-- pre-correction guess and refuses. The literal value is carried
-- from source into the emitted code, never hardcoded.
checkMulCase :: AstExpr -> AstIdent -> Either String (Integer, AstIdent, AstExpr)
checkMulCase expr rWant = case expr of
  AstCase (AstOp (PrimOp "*#") [AstVar rUse, AstLitArg lit] [AstRep "int"] _)
      mulBind (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] cont]
    | rUse == rWant
    , binderReps mulBind == [AstRep "int"] && validLocal (binderIdent mulBind) -> do
        litVal <- asIntLit lit
        Right (litVal, binderIdent mulBind, cont)
  AstCase (AstOp (PrimOp "*#") _ _ _) _ _ _ ->
    Left (family ++ " multiply step does not scrutinize PrimAlt Int with a single binderless DefaultAlt")
  AstCase (AstOp (PrimOp name) _ _ _) _ _ _ ->
    Left (family ++ " multiply step names a different primop: " ++ name)
  _ -> Left (family ++ " arithmetic tail is not the multiply case on the atomically int")

-- | The terminal add step: @case +# [m, c] of s -> MkSolo# [s]@ with
-- the product and the observed int as operands. Like the multiply
-- step the case scrutinizes @PrimAlt Int@ with exactly one
-- @DefaultAlt@ alternative binding nothing: the sum rides the case
-- binder, and the terminal @MkSolo#@ wrap applies to that same case
-- binder. The @MkSolo#@ wrap is the frontend value convention for a
-- terminal unboxed int and erases at lowering.
checkPlusCase :: AstExpr -> AstIdent -> AstIdent -> Either String AstIdent
checkPlusCase expr mulWant readWant = case expr of
  AstCase (AstOp (PrimOp "+#") [AstVar mulUse, AstVar readUse] [AstRep "int"] _)
      sumBind (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] term]
    | mulUse == mulWant
    , readUse == readWant
    , binderReps sumBind == [AstRep "int"] && validLocal (binderIdent sumBind) ->
        case term of
          AstCon wrapCon [AstVar sumUse] _
            | wrapCon == mkSoloCon, sumUse == binderIdent sumBind ->
                Right (binderIdent sumBind)
          _ -> Left (family ++ " arithmetic result is not the MkSolo wrap of the final int")
  AstCase (AstOp (PrimOp "+#") _ _ _) _ _ _ ->
    Left (family ++ " add step does not scrutinize PrimAlt Int with a single binderless DefaultAlt")
  AstCase (AstOp (PrimOp name) _ _ _) _ _ _ ->
    Left (family ++ " add step names a different primop: " ++ name)
  _ -> Left (family ++ " arithmetic tail is not the add case on the product and observed ints")

-- | One source @Int#@ literal carried into emitted code: exactly the
-- @int@-typed machine literal in signed 64-bit range.
asIntLit :: AstLiteral -> Either String Integer
asIntLit (NumberLiteral "int" text) = case readMaybe text of
  Just value
    | value >= -(2 ^ (63 :: Int)) && value < 2 ^ (63 :: Int) -> Right value
  _ -> Left (family ++ " arithmetic literal is not a 64-bit signed Int# literal")
asIntLit _ = Left (family ++ " arithmetic operand is not an Int# literal")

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

-- | The statics-table slot of the owned con-static initial value.
initialStaticSlot :: ModuleRequest -> LM.Identity -> Either String Int
initialStaticSlot req key =
  case [(n, LM.staticEntryKind row) | (n, row) <- zip [0..] (mrStatics req), LM.staticEntryId row == key] of
    [(slot, "static")] -> Right slot
    [] -> Left (family ++ " initial value has no con-static slot in the request statics")
    [(_, kind)] -> Left (family ++ " initial con-static row carries the wrong lifetime: " ++ kind)
    _ -> Left (family ++ " initial value has duplicate con-static rows in the request statics")

-- | The @infos@ index of the owned action worker: a function
-- placement row with a valid label and exactly the two source formals
-- (the @TVar#@ formal plus the erased void formal). The worker result
-- representation is sibling-owned (workers return unboxed tuples or
-- words depending on their own lane) and never constrains the caller.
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
          Just 2 -> Right (fromInteger l)
          _ -> Left (family ++ " action worker placement arity is not the TVar-plus-void pair")
        _ -> Left (family ++ " action worker has no valid label")
    [] -> Left (family ++ " request has no action worker placement row")
    _ -> Left (family ++ " request has duplicate action worker placement rows")

-- ------------------------------------------------- RTS triples

-- | The exact runtime triples this lowering emits. The four effects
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

-- | @Stm.newTVar@ (@Stm.java@: allocate an unbound @TVar@).
newTVarTriple :: (String, String, String)
newTVarTriple = ("ghcjvm.rts.Stm", "newTVar", "(Ljava/lang/Object;)Lghcjvm/rts/TVar;")

-- | @Stm.readTVarIO@ (@Stm.java@: acquire-read without a
-- transaction).
readTVarIOTriple :: (String, String, String)
readTVarIOTriple =
  ("ghcjvm.rts.Stm", "readTVarIO", "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")

-- | The four proposed STM admissions this spine emits (a subset of
-- the sibling 'ModuleStmAppLower.proposedStmAppAdmissions' values,
-- pinned here byte-for-byte).
proposedStmEntrySeqAdmissions :: [(String, String, String)]
proposedStmEntrySeqAdmissions =
  [ atomicallyPushTriple
  , enterNullaryTriple
  , newTVarTriple
  , readTVarIOTriple
  ]

-- ------------------------------------------------- method infos

-- | The resume claims the request carries: the force-atom
-- @CaseResume@ at @entryLabel+1@ with one incoming ref (the
-- atomically result box in @r[0]@) and one saved ref (the @TVar#@),
-- the force-read @CaseResume@ at @entryLabel+2@ with one incoming
-- ref (the forced atom value in @r[0]@) and one saved ref (the
-- @TVar#@), and the terminal @CaseWordResume@ at @entryLabel+3@
-- with one incoming ref (the forced read value in @r[0]@) and one
-- saved word (the atom int). The terminal frame carries no saved
-- ref: the @TVar#@ is live only through the force resumes (the
-- terminal pops it nowhere and loads it nowhere), so the word
-- resume claims exactly the frozen @CaseWordResume@ shape
-- (1 incoming ref, 0 saved refs, 1 saved word).
entrySeqResumes :: Integer -> [CaseResume]
entrySeqResumes entryLabel =
  [ CaseResume (entryLabel + 1) 1 1
  , CaseResume (entryLabel + 2) 1 1
  , CaseWordResume (entryLabel + 3) 1 0 1
  ]

-- | The entry @Function@ row plus the three resume @ReturnPoint@
-- rows the parent files. The resume derivation matches the
-- collection rule for @CaseResume@\/@CaseWordResume@ rows
-- byte-for-byte (arity @1@; @R@\/@F1@: @0W1R@ incoming, @0W1R@
-- saved; @F2@: @0W1R@ incoming, @1W0R@ saved).
entrySeqMethodInfos :: Integer -> [MethodInfo]
entrySeqMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 1 0 0 0 0 False
  , MethodInfo (fromInteger (entryLabel + 1)) ReturnPoint ("b" ++ show (entryLabel + 1)) 1 0 1 0 1 False
  , MethodInfo (fromInteger (entryLabel + 2)) ReturnPoint ("b" ++ show (entryLabel + 2)) 1 0 1 0 1 False
  , MethodInfo (fromInteger (entryLabel + 3)) ReturnPoint ("b" ++ show (entryLabel + 3)) 1 0 1 1 0 False
  ]

-- | The sibling-owned resume @ReturnPoint@ rows alone (the rows the
-- entry method must not double-file, mirroring the sat private-row
-- rule).
entrySeqResumeInfos :: Integer -> [MethodInfo]
entrySeqResumeInfos entryLabel = drop 1 (entrySeqMethodInfos entryLabel)

-- | The operand reference pair the producer covers: the action
-- worker and the con-static initial value, in spine order.
entrySeqOperandRefs :: EntrySeqShape -> Maybe [LM.Identity]
entrySeqOperandRefs shape = Just [esWorkerKey shape, esInitialKey shape]

-- ------------------------------------------------- lowering prelude

-- | The re-derived source proof with all request placement metadata:
-- the shape, the entry, force-atom, force-read and terminal labels,
-- the worker @infos@ index and the initial-value statics slot. Every
-- lowering entry point runs this prelude, so a forged alternative
-- refuses before any method is minted.
seqPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (EntrySeqShape, Int, Int, Int, Int, Int, Int)
seqPrelude doc req alt = do
  unless (isCaseAlt alt)
    (Left (family ++ " application alternative is not a case-resume body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- entrySeqDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  let resume = label + 1
      forceRead = label + 2
      terminal = label + 3
  unless (toInteger terminal <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == entrySeqResumes (toInteger label))
    (Left (family ++ " body alternative resumes disagree with the entry-seq protocol"))
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["int"]
      && rbaRefs alt == [esWorkerKey shape, esInitialKey shape]
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == esEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkEntryRow alt entryRow shape
  workerLabel <- workerRowLabel req (esWorkerKey shape)
  initialSlot <- initialStaticSlot req (esInitialKey shape)
  unless (workerLabel `notElem` [resume, forceRead, terminal])
    (Left (family ++ " action worker label collides with the resume placement"))
  Right (shape, label, resume, forceRead, terminal, workerLabel, initialSlot)
  where
    checkEntryRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["int"]
          && mbRefs row == [esWorkerKey shape_, esInitialKey shape_] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its void-formal source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Slot plan, shared by the entry method: 0 module, 1 fiber, 2 the
-- runtime @TVar#@, 3-5 the @Pap@ env scratch arrays, 6 the action
-- @Pap@.
tvSlot, wordsSlot, refsSlot, tagsSlot, actionSlot :: Int
tvSlot = 2
wordsSlot = 3
refsSlot = 4
tagsSlot = 5
actionSlot = 6

-- | Slot plan, shared by the force chain: 2 the restored @TVar#@,
-- 3 the observed box, 4 the atomically int (long: 4-5), 6 the
-- observed int (long: 6-7), 8 the final sum (long: 8-9). Longs never
-- overlap: each word local owns its pair.
readSlot, atomWordSlot, readWordSlot, sumSlot :: Int
readSlot = 3
atomWordSlot = 4
readWordSlot = 6
sumSlot = 8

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

-- | Lower the entry method @b\<E\>@: the @newTVar#@ effect, the action
-- @Pap@ through the existing capture interface, the explicit reserve
-- plus the @TVar#@ save and resume-point install on the Haskell
-- stack, the @AtomicallyFrame.push@ through the boolean failure
-- branch, and the @Stm.enterNullaryAction@ entry of the action. No
-- continuation runs here: on normal return the frame commits and the
-- resume method continues.
lowerStmEntrySeqEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqEntry doc req alt = do
  (shape, label, resume, _, _, workerLabel, initialSlot) <- seqPrelude doc req alt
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
  captureOps <- case satCaptureOps (SatCapture (esWorker shape) [] [esTv shape] 1) [(esTv shape, tvSlot)] site of
    Right ops -> Right ops
    Left why -> Left (family ++ " action capture disagrees with source: " ++ why)
  let (pushOwner, pushName, pushDesc) = atomicallyPushTriple
      (enterOwner, enterName, enterDesc) = enterNullaryTriple
      (newOwner, newName, newDesc) = newTVarTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt initialSlot
           , FArrayLoad
           , FInvokeStatic newOwner newName newDesc
           , FStoreRef tvSlot
           ]
        ++ captureOps
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 2
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
           , FIfNe resLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel resLabel
           , FLoadRef 1, FLoadRef tvSlot
           , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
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
    (esEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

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
-- every force method opens with (the ENTER dispatch pushes the marker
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
pushResume :: String -> Int -> [FinishedOp]
pushResume owner idx =
  [ FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  ]

-- | The exact bounded reservation window: fiber receiver, word and
-- reference counts, the @reserveCurrentSegment@ call, the @IfNe@
-- success edge, the untouched @reserveFailed@ failure return. Resume
-- heads reserve the segment (never the entry @reserve@). The budget
-- follows the sibling rule bit-for-bit: @w@ counts the pushed words,
-- @r@ counts the pushed refs plus the pushed resume @Info@.
reserveSegment :: String -> Int -> Int -> [FinishedOp]
reserveSegment ok w r =
  [ FLoadRef 1
  , FLdcInt w
  , FLdcInt r
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
  , FIfNe ok
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel ok
  ]

-- | Lower the force-atom resume @b\<R\>@: pop the frame point and the
-- saved @TVar#@, save the @TVar#@ across the force, install the
-- force-read resume, stage the atomically result box from @r[0]@ and
-- ENTER it. The box is never cast here: @F1@ unboxes only after this
-- entry returns the forced WHNF value. Reserve budget @(0,2)@: one
-- pushed ref plus the pushed resume @Info@.
lowerStmEntrySeqForceAtom :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqForceAtom doc req alt = do
  (shape, _, resume, forceRead, _, _, _) <- seqPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo resume ReturnPoint ("b" ++ show resume) 1 0 1 0 1 False
      code = [FLabel ("b" ++ show resume)]
        ++ reserveSegment ("b" ++ show resume ++ "ok") 0 2
        ++ popFrameHead
        ++ [ FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
           , FStoreRef tvSlot
           , FLoadRef 1
           , FLoadRef tvSlot
           , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
           ]
        ++ pushResume owner forceRead
        ++ stageBox
        ++ enterStatus
  Right (FinishedMethod
    (esEntry shape)
    owner
    ("b" ++ show resume) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

-- | Lower the force-read resume @b\<F1\>@: pop the frame point and
-- the saved @TVar#@, unbox the forced atom value (WHNF: the @R@
-- entry returned it), run the @readTVarIO#@ observe over the saved
-- @TVar#@ local (checkcast to @TVar@ first — the local rides @popR@
-- as @Object@), save the atom word across the force, install the
-- terminal resume, stage the observed box and ENTER it. The read box
-- is never cast here. Reserve budget @(1,2)@: one pushed word, one
-- pushed ref, plus the pushed resume @Info@.
lowerStmEntrySeqForceRead :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqForceRead doc req alt = do
  (shape, _, _, forceRead, terminal, _, _) <- seqPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo forceRead ReturnPoint ("b" ++ show forceRead) 1 0 1 0 1 False
      (_, _, readDesc) = readTVarIOTriple
      code = [FLabel ("b" ++ show forceRead)]
        ++ reserveSegment ("b" ++ show forceRead ++ "ok") 1 1
        ++ popFrameHead
        ++ [ FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
           , FStoreRef tvSlot
           ]
        ++ bankRef 0
        ++ [ FCheckCast "ghcjvm.rts.Con$W1"
           , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
           , FStoreWord atomWordSlot
           , FLoadRef tvSlot
           , FCheckCast "ghcjvm.rts.TVar"
           , FInvokeStatic "ghcjvm.rts.Stm" "readTVarIO" readDesc
           , FStoreRef readSlot
           , FLoadRef 1
           , FLoadWord atomWordSlot
           , FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" "(J)V"
           ]
        ++ pushResume owner terminal
        ++ [ FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FLoadRef readSlot
           , FArrayStore
           ]
        ++ enterStatus
  Right (FinishedMethod
    (esEntry shape)
    owner
    ("b" ++ show forceRead) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

-- | Lower the terminal resume @b\<F2\>@: pop the frame point and
-- the saved atom word, unbox the forced read value (WHNF: the @F1@
-- entry returned it), replay the source arithmetic on the word lane,
-- publish the final word into @Fiber.w[0]@ and return the
-- dispatcher status @Abi.RETURN@ (2). The @TVar#@ rides no terminal
-- frame: it is live only through the force resumes, so the word
-- resume claims the frozen shape with zero saved refs. No reserve:
-- the terminal pushes nothing and enters nothing.
lowerStmEntrySeqTerminal :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqTerminal doc req alt = do
  (shape, _, _, _, terminal, _, _) <- seqPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo terminal ReturnPoint ("b" ++ show terminal) 1 0 1 1 0 False
      code = [FLabel ("b" ++ show terminal)]
        ++ popFrameHead
        ++ [ FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popW" "()J"
           , FStoreWord atomWordSlot
           ]
        ++ bankRef 0
        ++ [ FCheckCast "ghcjvm.rts.Con$W1"
           , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
           , FStoreWord readWordSlot
           , FLoadWord atomWordSlot
           , FLdcLong (esMulLit shape)
           , FLMul
           , FLoadWord readWordSlot
           , FLAdd
           , FStoreWord sumSlot
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0
           , FLoadWord sumSlot
           , FArrayStoreLong
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (esEntry shape)
    owner
    ("b" ++ show terminal) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 10 [info] code)

-- | Lower the whole spine: the entry method plus the three resume
-- methods, in label order, under the shared entry binding.
lowerStmEntrySeqMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerStmEntrySeqMethods doc req alt = do
  entry <- lowerStmEntrySeqEntry doc req alt
  forceAtom <- lowerStmEntrySeqForceAtom doc req alt
  forceRead <- lowerStmEntrySeqForceRead doc req alt
  terminal <- lowerStmEntrySeqTerminal doc req alt
  Right [entry, forceAtom, forceRead, terminal]

-- | Assembly re-derivation: re-lower the bound entry through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkStmEntrySeqJoin doc req alt supplied = do
  fresh <- lowerStmEntrySeqMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied methods disagree with the re-derived methods"))
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

1. Produce dispatch (native-hs\/plan\/ModuleProduce.hs, guard
chain beside the catchRetryAppShape line; import ModuleStmEntrySeq
(entrySeqShape, entrySeqFacts, entrySeqOperandRefs, entrySeqResumes)):

      else if entrySeqShape doc ident then assembleEntrySeqAlt ident entryGlobal blockGlobals

   Assembler (beside assembleCatchRetryAppAlt; placement owns four
   contiguous labels, the entry plus its three resumes):

    assembleEntrySeqAlt ident_ label labels = do
      unless (labels == [label, label + 1, label + 2, label + 3]) (Left "STM entry-seq placement needs the entry plus its three resume labels")
      shape <- case entrySeqFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM entry-seq placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case entrySeqOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM entry-seq operands are not top-level values: " ++ LM.identityKey ident_)
      let binding = ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["int"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info") ["void"] [] Nothing))
          alt = RefCaseBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["int"]
            (entrySeqResumes (toInteger label))
      pure (ident_, binding, Nothing, Just alt)

   The guard must sit before the summarizeStmAppDiagnosis refusal
   fallthrough (that line already names these entries as outside the
   producer scope) and before the caseShape fallthrough.

2. Collection (native-hs\/plan\/ModuleCollection.hs): the
resume claim rows for entry-seq alternatives derive from
'bodyAltResumes' exactly like REF-case resumes (the existing
'claims ++ schedPrivs == expected' check gains an entry-seq
alternative: expected claims are the entry info plus
'entrySeqResumeInfos' for the proven shape — two @CaseResume@ rows
(@R@, @F1@: 1 incoming ref, 1 saved ref) plus one @CaseWordResume@
row (@F2@: 1 incoming ref, 0 saved refs, 1 saved word) — and all four
supplied methods join under the one binding through
'checkStmEntrySeqJoin'). The entry method must not double-file the
resume rows: its infos carry only the entry row. The worker label
must avoid all three resume labels.

3. Validator (native-hs\/plan\/FinishedMethod.hs; Root
review): admit exactly 'proposedStmEntrySeqAdmissions' into
admittedStatics (no new triple: the force chain emits no @Apply@
static at all — the force is a raw @r[0]@-stage plus @Abi.ENTER@
return for the dispatcher loop, which enters the staged closure
through the existing RTS path), and extend
checkFrameDiscipline with the entry-seq entry role (explicit reserve
plus one ref push plus one resume pushInfo plus boolean-push
application static with the IfNe\/reserveFailed branch plus
Stm.enterNullaryAction, no raw pops) and the two force roles plus
the terminal role: force-atom (@R@: reserveCurrentSegment (0,2),
popR-plus-pop frame head, one saved popR, one ref push, one resume
pushInfo, @r[0]@ stage, @Abi.ENTER@ return, no cast) and force-read
(@F1@: reserveCurrentSegment (1,2), popR-plus-pop frame head, one
saved popR, exactly one @Con$W1@ unbox of the forced atom value, one
ref push plus one word push, one resume pushInfo, @r[0]@ stage,
@Abi.ENTER@ return) and the terminal (@F2@: popR-plus-pop frame
head, one saved popW plus one saved popR, exactly one @Con$W1@
unbox of the forced read value, word arithmetic, word publish plus
RETURN status, no reserve, no pushes).

4. Makefile (beside native-stm-app-lower-check-build): an
exact -i closure build of native-hs\/plan\/ModuleStmEntrySeqCheck.hs
with its own owned obj\/dumps (pure legs, no tools needed).
-}
