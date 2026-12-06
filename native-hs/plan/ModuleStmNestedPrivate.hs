-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Shared source proof for the nested-sat @catchSTM#@ private family
-- (@writeProtected@ in the captured @CatchStmEntry@ frontend output:
-- an entry whose body is a spine of two nested non-recursive sat lets
-- ending in the @catchSTM#@ primop application, where the child
-- operand is an action-form sat (one erased void formal) and the
-- handler operand is a handler-form sat (the lifted exception formal
-- plus one erased void formal)).
--
-- SOURCE ONLY for shapes; the lowering mints complete methods
-- through the EXISTING native scheduling\/case\/capture machinery
-- ('ModuleSchedSat' capture planning plus the @Pap@ descriptor and
-- cloning constructor, the existing @FinishedOp@ vocabulary). It
-- performs no producer\/collection\/envelope\/validator edits (see
-- the seam proposal in the sibling private lanes, which the parent
-- applies), never invents RTS APIs, and never weakens an existing
-- refusal.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@) and the
-- admitted production capture:
--
-- @
-- writeProtected tv _ = let satH ds _ = case ds of
--                         I# ww -> case $wwriteHandler tv ww void# of
--                           wild1:int -> MkSolo# ww2 ->
--                             let sat = I# ww2 in MkSolo# sat
--                       in let satC _ = discardBody tv void#
--                       in catchSTM# satC satH void#
-- @
--
-- * the outer let binds the handler sat (two formals: the lifted
--   exception plus one erased void) closing over exactly the entry tv,
--   forcing the exception through the outer @Int@ case, passing the
--   unboxed word plus the entry tv into the owned write-word worker
--   (@$wwriteHandler@: @tv@ @[unlifted]@, @ww@ @[int]@, void; the
--   existing 'ModuleStmEntrySeqWorker.entrySeqWriteWordDiagnosis'
--   family), then reboxing the delivered word into the
--   source-declared single-int constructor;
-- * the inner let binds the child-action sat (one erased void formal)
--   closing over exactly the entry tv, directly applying the owned
--   closed write-then-raise worker (@discardBody@: the existing
--   'ModuleStmSeq.stmWriteSeqDiagnosis' family);
-- * the final body is the @catchSTM#@ primop application reading
--   @[child, handler, void#]@.
--
-- No sat is dead: every flattened sat flows into the primop
-- operands, and the child is always the action form. Single-sat
-- entries stay with the sibling sat lane: one sat refuses here and
-- belongs there, so the two lanes are disjoint by construction.
--
-- Logical-VOID-arity\/physical-bank discipline (ADR0018): the
-- declared formal arity of each private row is its source formal
-- count while the erased void formals ride no bank; word-lane frees
-- ride @Fiber.w@ and reference-lane frees ride @Fiber.r@. The
-- handler-entry row additionally counts the applied exception the RTS
-- delivers through the saturated handler @Pap@: the capture
-- environment (@tv@) rides ahead of the source formals
-- (@Pap.enter@ installs capture refs before applied refs), so the
-- entry reads @tv@ from @r[0]@ and the exception from @r[1]@.
--
-- Method set: the entry method alone (@b\<E\>@, @Function@, owned by
-- the sibling nested-sat entry lane) plus four sibling-placed rows
-- filed through 'stmSatNestPrivateMethodInfos': the child action
-- (@E+1@, @Function@), the handler entry (@E+2@, @Function@), the
-- handler force resume (@E+3@, @ReturnPoint@, one incoming ref and
-- one saved ref: the forced box arrives in @r[0]@ while the staged tv
-- waits below the resume frame) and the handler word-result resume
-- (@E+4@, @ReturnPoint@, one incoming word, nothing saved).
-- The truthful forcing needs all four: the handler sat forces a
-- possibly-thunk exception (never unboxed eagerly), so the entry
-- ENTERs it and the force resume unboxes only the WHNF value the
-- source case scrutinizes.
module ModuleStmNestedPrivate
  ( NestedPrivateShape (..)
  , nestedPrivateShape
  , nestedPrivateFacts
  , nestedPrivateDiagnosis
  , planNestedCapture
  , nestedChildInfo
  , nestedHandlerEntryInfo
  , nestedHandlerResumeInfos
  , nestedHandlerResumes
  , nestedWriteTVarTriple
  , nestedApplyVoidTriple
  , nestedApplyRefTriple
  , nestedApplyWordTriple
  , nestedPapDescriptorTriple
  , nestedPapOfNTriple
  , nestedConInitTriple
  , nestedChargeTriple
  , proposedNestedPrivateAdmissions
  , loadInfo
  , isPlainAlt
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedOp (..)
  , InfoKind (Function, ReturnPoint)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc
  , AstExpr (..)
  , AstIdent (..)
  , AstRep (..)
  , AstRhs (..)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt, AlgAlt)
  , AstConstructor (AstConstructor)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astConstructors
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  )
import ModuleRequest
  ( CaseResume (..)
  , RefBodyAlt (..)
  )
import ModuleSchedSat
  ( SatCapture (..)
  , satCapturePlan
  , satPrivateInfo
  )
import ModuleSchedSeq (SchedSat (..))
import ModuleStmApp
  ( CatchSatForm (..)
  , CatchStmAppShape (..)
  , catchStmAppDiagnosis
  , catchStmNestedSats
  )
import qualified ModuleStmAppLower as AppLower
import ModuleStmSeq
  ( StmWriteSeqShape (..)
  , isVoidToken
  , stmWriteSeqDiagnosis
  )
import ModuleStmEntrySeqWorker
  ( StmWriteWordShape (..)
  , entrySeqWriteWordDiagnosis
  )

family :: String
family = "stm catchSTM# nested private"

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted void operand besides the
-- entry's own erased void formal. Same spelling the sibling STM
-- lanes pin.
voidGlobal :: AstIdent
voidGlobal =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | The unboxed-tuple result constructor every multi case in this
-- family scrutinizes or builds (same spelling the sibling sat-action
-- lowering pins).
mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

-- | The source-declared single-int constructor the outer case
-- unboxes and the rebox let rebuilds.
iHashCon :: AstIdent
iHashCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

-- | The @Int@ tycon the outer handler case pins.
intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

-- ------------------------------------------------------- source gates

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
    not (null name) && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | A lifted box formal: a local @v@-namespace binder carrying exactly
-- the lifted representation, under any name.
isLiftedFormal :: AstBinder -> Bool
isLiftedFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"]
      && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | An erased local void formal: a local @v@-namespace binder with no
-- representations, under any name.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | An unlifted local formal: a local @v@-namespace binder carrying
-- exactly the unlifted representation, under any name.
isUnliftedFormal :: AstBinder -> Bool
isUnliftedFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "unlifted"]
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

-- | The void token at a site inside the entry scope: the erased
-- global @void#@ or the entry's own erased void formal.
isEntryVoid :: AstIdent -> AstBinder -> Bool
isEntryVoid tok entryFormal =
  tok == voidGlobal || tok == binderIdent entryFormal

-- ------------------------------------------------- spine shape proof

-- | Facts for one nested-sat private spine: the entry, the child sat
-- and its proven write-then-raise worker (plus the worker's written
-- value and raise-target identities the child action inlines), the
-- shared entry tv, the handler sat and its proven write-word worker,
-- the rebox constructor, the planned captures for both sats, and the
-- erased void formals each sat binds.
data NestedPrivateShape = NestedPrivateShape
  { npsEntry :: LM.Identity
  , npsChild :: AstIdent
  , npsChildWorker :: AstIdent
  , npsChildWorkerKey :: LM.Identity
  , npsChildWriteValue :: LM.Identity
  , npsChildRaiseCaf :: LM.Identity
  , npsChildVoid :: AstBinder
  , npsChildCapture :: SatCapture
  , npsTv :: AstIdent
  , npsHandler :: AstIdent
  , npsHandlerWorker :: AstIdent
  , npsHandlerWorkerKey :: LM.Identity
  , npsHandlerVoid :: AstBinder
  , npsHandlerCapture :: SatCapture
  , npsBoxCon :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a nested-sat private spine by its full inventory
-- identity. Generated names play no role.
nestedPrivateShape :: AstDoc -> LM.Identity -> Bool
nestedPrivateShape doc wanted =
  either (const False) (const True) (nestedPrivateDiagnosis doc wanted)

-- | Total recognition over 'nestedPrivateDiagnosis'.
nestedPrivateFacts :: AstDoc -> LM.Identity -> Maybe NestedPrivateShape
nestedPrivateFacts doc wanted =
  either (const Nothing) Just (nestedPrivateDiagnosis doc wanted)

-- | Diagnose one identity against the nested-sat private family:
-- 'Right' carries the entry, sat, worker, tv, rebox and capture
-- facts; 'Left' names the first source deviation.
nestedPrivateDiagnosis :: AstDoc -> LM.Identity -> Either String NestedPrivateShape
nestedPrivateDiagnosis doc wanted = do
  shape <- catchStmAppDiagnosis doc wanted
  unless (length (csaSats shape) == 2)
    (Left (family ++ " family does not bind exactly two sats"))
  quads <- catchStmNestedSats doc wanted
  childQuad <- findQuad (csaChild shape) quads
  handlerQuad <- findQuad (csaHandler shape) quads
  case childQuad of
    (_, _, CatchSatAction, _) -> Right ()
    _ -> Left (family ++ " nested child is not a sat action")
  case handlerQuad of
    (_, _, CatchSatHandler, _) -> Right ()
    _ -> Left (family ++ " nested handler is not a sat handler")
  formals <- AppLower.entryClosureFormals family doc wanted
  (tvB, _) <- case formals of
    [first, second]
      | isUnliftedFormal first && isVoidFormal second -> Right (first, second)
      | otherwise -> Left (family ++ " nested entry formals are not one unlifted tv plus one erased void token")
    _ -> Left (family ++ " nested entry formals are not one unlifted tv plus one erased void token")
  let tv = binderIdent tvB
      (_, childCaps, _, childBind) = childQuad
      (_, handlerCaps, _, handlerBind) = handlerQuad
  (childWorker, childWorkerKey, wshape, childVoid) <-
    checkNestedChildBody doc tv childCaps childBind
  (handlerWorker, handlerWorkerKey, handlerVoid, boxCon) <-
    checkNestedHandlerBody doc tv handlerCaps handlerBind
  childCapture <- planNestedCapture formals (csaChild shape) childCaps childVoid 1
  handlerCapture <- planNestedCapture formals (csaHandler shape) handlerCaps handlerVoid 2
  Right (NestedPrivateShape wanted (csaChild shape) childWorker childWorkerKey
    (swsValue wshape) (swsTarget wshape) childVoid childCapture tv
    (csaHandler shape) handlerWorker handlerWorkerKey handlerVoid handlerCapture boxCon)

-- | One flattened sat binding by its primop operand identity. The
-- identities come from the proven shape, so absence is an internal
-- disagreement, never a source deviation.
findQuad :: AstIdent -> [(AstIdent, [AstIdent], CatchSatForm, AstBind)]
  -> Either String (AstIdent, [AstIdent], CatchSatForm, AstBind)
findQuad ident quads = case [quad | quad@(qident, _, _, _) <- quads, qident == ident] of
  [quad] -> Right quad
  [] -> Left (family ++ " nested sat operand is not a flattened sat")
  _ -> Left (family ++ " nested sat operand is ambiguous in the flattened spine")

-- | Plan one nested sat capture: re-read the source closure formals
-- from the flattened binding (never guessed from the shape alone).
-- The returned capture rides the existing 'satCapturePlan' lanes;
-- @arityLeft@ is the source formal count, so the handler @Pap@ stays
-- a two-argument closure and the child @Pap@ a one-argument action.
planNestedCapture :: [AstBinder] -> AstIdent -> [AstIdent] -> AstBinder -> Int
  -> Either String SatCapture
planNestedCapture formals ident captures voidFormal arity = do
  capture <- case satCapturePlan formals (SchedSat ident captures voidFormal) of
    Right planned -> Right planned
    Left why -> Left (family ++ " nested sat capture disagrees with source: " ++ why)
  Right (capture { satArityLeft = arity })

-- | The child-action sat body proof: a reentrant lifted closure over
-- exactly the proven capture list and one erased void formal, whose
-- body directly applies the owned closed write-then-raise worker to
-- the entry tv plus the void token. Returns the worker ident and key,
-- the proven worker shape (carrying the inlined value and raise
-- identities) and the sat void formal.
checkNestedChildBody :: AstDoc -> AstIdent -> [AstIdent] -> AstBind
  -> Either String (AstIdent, LM.Identity, StmWriteSeqShape, AstBinder)
checkNestedChildBody doc tv captures (AstBind binder rhs) = case rhs of
  AstConRhs _ _ _ _ -> Left (family ++ " nested child sat is not a closure")
  AstClosure update _ free args body typeReps deadEnd -> do
    unless (update == "reentrant")
      (Left (family ++ " nested child sat is not reentrant"))
    unless (free == captures)
      (Left (family ++ " nested child sat captures disagree with the proven shape"))
    unless (binderReps binder == [AstRep "lifted"])
      (Left (family ++ " nested child sat binder is not lifted"))
    voidFormal <- case args of
      [formal]
        | isVoidFormal formal -> Right formal
        | otherwise -> Left (family ++ " nested child sat does not take exactly one erased void formal")
      _ -> Left (family ++ " nested child sat does not take exactly one erased void formal")
    unless (typeReps == Just [AstRep "lifted"])
      (Left (family ++ " nested child sat result is not lifted"))
    unless (deadEnd == Nothing)
      (Left (family ++ " nested child sat carries a dead-end marker"))
    (workerFun, tvUse, tokUse) <- case body of
      AstApp workerFun [AstVar tvUse, AstVar tokUse] -> Right (workerFun, tvUse, tokUse)
      AstApp _ _ ->
        Left (family ++ " nested child sat application does not take exactly the tv and void operands")
      _ -> Left (family ++ " nested child sat body is not the direct worker application")
    unless (tvUse == tv)
      (Left (family ++ " nested child sat application does not pass the entry tv"))
    unless (tvUse `elem` captures)
      (Left (family ++ " nested child sat tv does not ride the capture environment"))
    unless (isVoidToken (binderIdent voidFormal) tokUse)
      (Left (family ++ " nested child sat application token is not the void token"))
    workerKey <- case bindingIdentity workerFun of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " nested child worker is outside the source module"))
        Right key
      Nothing -> Left (family ++ " nested child sat applied worker is not a top-level value")
    wshape <- case stmWriteSeqDiagnosis doc workerKey of
      Right proven -> Right proven
      Left why -> Left (family ++ " nested child worker is not a proven closed write-then-raise worker: " ++ why)
    unless (swsTv wshape == tvUse)
      (Left (family ++ " nested child worker does not write the applied tv"))
    Right (workerFun, workerKey, wshape, voidFormal)

-- | The handler sat body proof: a reentrant lifted closure over
-- exactly the proven capture list and the exception-plus-void
-- formals, whose body forces the exception through the outer @Int@
-- case, passes the entry tv plus the unboxed word into the owned
-- write-word worker through the inner @MkSolo#@ case, and reboxes the
-- delivered word into the source-declared single-int constructor.
-- Returns the worker ident and key, the sat void formal and the rebox
-- constructor.
checkNestedHandlerBody :: AstDoc -> AstIdent -> [AstIdent] -> AstBind
  -> Either String (AstIdent, LM.Identity, AstBinder, AstIdent)
checkNestedHandlerBody doc tv captures (AstBind binder rhs) = case rhs of
  AstConRhs _ _ _ _ -> Left (family ++ " nested handler sat is not a closure")
  AstClosure update _ free args body typeReps deadEnd -> do
    unless (update == "reentrant")
      (Left (family ++ " nested handler sat is not reentrant"))
    unless (free == captures)
      (Left (family ++ " nested handler sat captures disagree with the proven shape"))
    unless (binderReps binder == [AstRep "lifted"])
      (Left (family ++ " nested handler sat binder is not lifted"))
    (dsFormal, voidFormal) <- case args of
      [first, second]
        | isLiftedFormal first && isVoidFormal second -> Right (first, second)
        | otherwise -> Left (family ++ " nested handler sat does not take the exception formal plus one erased void formal")
      _ -> Left (family ++ " nested handler sat does not take the exception formal plus one erased void formal")
    unless (typeReps == Just [AstRep "lifted"])
      (Left (family ++ " nested handler sat result is not lifted"))
    unless (deadEnd == Nothing)
      (Left (family ++ " nested handler sat carries a dead-end marker"))
    unless (tv `elem` captures)
      (Left (family ++ " nested handler sat tv does not ride the capture environment"))
    checkHandlerOuterCase doc body dsFormal voidFormal tv

-- | The outer force case: the scrutinee is the direct application of
-- the @ds@ formal to no arguments through the @alg Int@ case binding
-- the int word through the single @I#@ alternative, whose body is the
-- inner worker case.
checkHandlerOuterCase :: AstDoc -> AstExpr -> AstBinder -> AstBinder -> AstIdent
  -> Either String (AstIdent, LM.Identity, AstBinder, AstIdent)
checkHandlerOuterCase doc body dsFormal voidFormal tv = case body of
  AstCase (AstApp dsFun dsArgs) outerBinder altType alts -> do
    unless (dsFun == binderIdent dsFormal && null dsArgs)
      (Left (family ++ " nested handler scrutinee is not the bare exception application"))
    unless (binderReps outerBinder == [AstRep "lifted"] && validLocal (binderIdent outerBinder))
      (Left (family ++ " nested handler outer case binder is not one lifted local"))
    case altType of
      AlgAlt algTy | algTy == intTycon -> Right ()
      _ -> Left (family ++ " nested handler outer case is not the Int case")
    (wwBind, inner) <- case alts of
      [AstAlt (DataAlt altC) [ww] cont]
        | altC == iHashCon -> Right (ww, cont)
        | otherwise -> Left (family ++ " nested handler outer alternative does not case on I#")
      _ -> Left (family ++ " nested handler outer case does not bind exactly one I# alternative")
    unless (isIntWordFormal wwBind)
      (Left (family ++ " nested handler outer int binder is not one int local"))
    case [() | AstConstructor decl _ _ 1 (FieldReps [AstRep "int"]) <- astConstructors doc
            , decl == iHashCon] of
      [_] -> Right ()
      _ -> Left (family ++ " nested handler unbox constructor is not a source-declared single-int constructor")
    checkHandlerInnerCase doc inner wwBind voidFormal tv
  AstCase _ _ _ _ ->
    Left (family ++ " nested handler scrutinee is not the applied exception formal")
  _ -> Left (family ++ " nested handler entry body is not the outer unbox case")

-- | The inner worker case: the scrutinee applies the owned write-word
-- worker directly to the entry tv plus the unboxed word plus the void
-- token, binding the delivered word through the @MkSolo#@
-- alternative. The alternative body reboxes through one
-- non-recursive sat let and ends in the @MkSolo#@ terminal.
checkHandlerInnerCase :: AstDoc -> AstExpr -> AstBinder -> AstBinder -> AstIdent
  -> Either String (AstIdent, LM.Identity, AstBinder, AstIdent)
checkHandlerInnerCase doc inner wwBind voidFormal tv = case inner of
  AstCase (AstApp workerFun workerArgs) innerBinder altType alts -> do
    (tvUse, wwUse, voidUse) <- case workerArgs of
      [AstVar first, AstVar second, AstVar third] -> Right (first, second, third)
      _ -> Left (family ++ " nested handler worker application is not the tv-plus-word-plus-void application")
    unless (tvUse == tv)
      (Left (family ++ " nested handler worker application does not pass the entry tv"))
    unless (wwUse == binderIdent wwBind)
      (Left (family ++ " nested handler worker application does not pass the unboxed word"))
    unless (isEntryVoid voidUse voidFormal)
      (Left (family ++ " nested handler void token is not the erased void token"))
    unless (binderReps innerBinder == [AstRep "int"] && validLocal (binderIdent innerBinder))
      (Left (family ++ " nested handler inner case binder is not one int local"))
    (ww2Bind, cont) <- case (altType, alts) of
      (MultiAlt 1, [AstAlt (DataAlt altC) [ww2] rest])
        | altC == mkSoloCon -> Right (ww2, rest)
        | otherwise -> Left (family ++ " nested handler inner alternative does not case on MkSolo#")
      _ -> Left (family ++ " nested handler inner case does not bind exactly one MkSolo alternative")
    unless (isIntWordFormal ww2Bind)
      (Left (family ++ " nested handler inner int binder is not one int local"))
    workerKey <- case bindingIdentity workerFun of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " nested handler worker is outside the source module"))
        Right key
      Nothing -> Left (family ++ " nested handler worker is not an owned top-level value")
    wshape <- case entrySeqWriteWordDiagnosis doc workerKey of
      Right proven -> Right proven
      Left why -> Left (family ++ " nested handler worker is not a proven write-word worker: " ++ why)
    unless (swwTv wshape == tvUse)
      (Left (family ++ " nested handler worker does not write the entry tv"))
    unless (swwWord wshape == wwUse)
      (Left (family ++ " nested handler worker does not return the unboxed word"))
    boxCon <- case cont of
      AstLet False [AstBind satBinder satRhs] terminal -> do
        con <- checkHandlerBox doc ww2Bind satBinder satRhs
        checkHandlerTerminal terminal satBinder
        Right con
      AstLet True _ _ ->
        Left (family ++ " nested handler sat rebox group is recursive")
      AstLetNoEscape _ _ _ ->
        Left (family ++ " nested handler inner alternative body is not the sat rebox let")
      AstLet False _ _ ->
        Left (family ++ " nested handler sat rebox let does not bind exactly one box")
      _ -> Left (family ++ " nested handler inner alternative body is not the sat rebox let")
    Right (workerFun, workerKey, voidFormal, boxCon)
  AstCase _ _ _ _ ->
    Left (family ++ " nested handler inner scrutinee is not the worker application")
  _ -> Left (family ++ " nested handler outer alternative body is not the inner worker case")

-- | The rebox: one non-recursive constructor right-hand side building
-- a source-declared single-int constructor over the delivered int
-- binder itself, never a stale binder.
checkHandlerBox :: AstDoc -> AstBinder -> AstBinder -> AstRhs -> Either String AstIdent
checkHandlerBox doc ww2Bind satBinder satRhs = do
  unless (binderReps satBinder == [AstRep "lifted"] && validLocal (binderIdent satBinder))
    (Left (family ++ " nested handler sat box binder is not one lifted local"))
  case satRhs of
    AstConRhs _ con [AstVar intUse] _
      | intUse == binderIdent ww2Bind -> case
          [() | AstConstructor decl _ _ 1 (FieldReps [AstRep "int"]) <- astConstructors doc, decl == con] of
          [_] -> Right con
          _ -> Left (family ++ " nested handler sat box constructor is not a source-declared single-int constructor")
      | otherwise -> Left (family ++ " nested handler sat box does not wrap the inner int")
    _ -> Left (family ++ " nested handler sat box is not a constructor right-hand side")

-- | The terminal: the @MkSolo#@ wrap of the reboxed sat variable
-- itself, never the delivered word or a stale binder.
checkHandlerTerminal :: AstExpr -> AstBinder -> Either String ()
checkHandlerTerminal term satBinder = case term of
  AstCon termCon [AstVar satUse] _
    | termCon == mkSoloCon, satUse == binderIdent satBinder -> Right ()
  _ -> Left (family ++ " nested handler terminal is not the MkSolo wrap of the reboxed int")

-- ------------------------------------------------------- method rows

-- | The child action @Function@ row at @entryLabel+1@: the sat name,
-- formal arity one, and the capture environment lanes from
-- 'satPrivateInfo' exactly as the scheduling @schedPrivateRows@ do.
-- The erased void formal rides no bank, so the incoming lanes are the
-- capture environment alone.
nestedChildInfo :: SatCapture -> Integer -> Either String MethodInfo
nestedChildInfo capture entryLabel = do
  let (name, _, w, r) = satPrivateInfo capture
      arity = satArityLeft capture
  unless (arity == 1)
    (Left (family ++ " nested private child arity disagrees with its action form"))
  Right (MethodInfo (fromInteger (entryLabel + 1)) Function name arity w r 0 0 False)

-- | The handler entry @Function@ row at @entryLabel+2@: the sat name,
-- formal arity two, and the capture environment lanes plus one
-- applied reference lane. The handler @Pap@ saturates through the
-- RTS-applied exception (@StmCatchOps.enterHandler@ applies the
-- exception, then the void frame delivers the void), so @Pap.enter@
-- installs the capture refs ahead of the applied exception: the entry
-- reads @tv@ from @r[0]@ and the exception from @r[1]@.
nestedHandlerEntryInfo :: SatCapture -> Integer -> Either String MethodInfo
nestedHandlerEntryInfo capture entryLabel = do
  let (name, _, w, r) = satPrivateInfo capture
      arity = satArityLeft capture
  unless (arity == 2)
    (Left (family ++ " nested private handler arity disagrees with its handler form"))
  Right (MethodInfo (fromInteger (entryLabel + 2)) Function name arity w (r + 1) 0 0 False)

-- | The sibling-owned handler resume @ReturnPoint@ rows: the force
-- resume at @entryLabel+3@ (one incoming ref, one saved ref: the
-- forced box arrives in @r[0]@ while the staged tv waits below the
-- resume frame) plus the word-result resume at @entryLabel+4@ (one
-- incoming word, nothing saved). The derivation matches the
-- collection rule for @CaseResume@\/@CaseWordResultResume@ rows
-- byte-for-byte, so the filed rows and the resume claims in
-- 'nestedHandlerResumes' agree by construction.
nestedHandlerResumeInfos :: Integer -> [MethodInfo]
nestedHandlerResumeInfos entryLabel =
  [ MethodInfo (fromInteger (entryLabel + 3)) ReturnPoint ("b" ++ show (entryLabel + 3)) 1 0 1 0 1 False
  , MethodInfo (fromInteger (entryLabel + 4)) ReturnPoint ("b" ++ show (entryLabel + 4)) 1 1 0 0 0 False
  ]

-- | The resume claims the collection files through its generic
-- @CaseResume@ rule: the force @CaseResume@ at @entryLabel+3@ (the
-- forced lifted box arrives in @r[0]@: one incoming ref, one saved
-- ref for the staged tv) plus the word-result @CaseWordResultResume@
-- at @entryLabel+4@ (the worker's delivered int in @w[0]@: no
-- incoming refs, no saved refs, one result word).
nestedHandlerResumes :: Integer -> [CaseResume]
nestedHandlerResumes entryLabel =
  [ CaseResume (entryLabel + 3) 1 1
  , CaseWordResultResume (entryLabel + 4) 0 0 1
  ]

-- ------------------------------------------------------- RTS triples

-- | The exact @Stm.writeTVar@ triple the child action tail uses
-- (verified @Stm.java@; admitted by the shared validator).
nestedWriteTVarTriple :: (String, String, String)
nestedWriteTVarTriple = ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")

-- | The exact @Apply.applyVoid@ tail triple the canonical CAF ENTER
-- uses (verified @Apply.java@; admitted by the shared validator; the
-- same spelling the write-then-raise worker family pins).
nestedApplyVoidTriple :: (String, String, String)
nestedApplyVoidTriple = ("ghcjvm.rts.Apply", "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | The generic reference-argument runtime transfer the handler force
-- resume uses to deliver the entry tv to the worker @Pap@.
-- (@Apply.java@: Pap or FUNCTION entry through @pap.applyRef@.)
nestedApplyRefTriple :: (String, String, String)
nestedApplyRefTriple = ("ghcjvm.rts.Apply", "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")

-- | The generic word-argument runtime transfer the handler force
-- resume uses to deliver the unwrapped word to the worker @Pap@.
-- (@Apply.java@: Pap or FUNCTION entry through @pap.applyWord@.)
nestedApplyWordTriple :: (String, String, String)
nestedApplyWordTriple = ("ghcjvm.rts.Apply", "applyWord", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")

-- | The exact @Pap@ descriptor triple the capture interface uses
-- (verified @Pap.java@; admitted by the shared validator).
nestedPapDescriptorTriple :: (String, String, String)
nestedPapDescriptorTriple = ("ghcjvm.rts.Pap", "descriptor", "(Ljava/lang/String;)Lghcjvm/rts/Info;")

-- | The exact cloning-factory triple the capture interface uses
-- (@Pap.ofN@; Pap is abstract sealed so there is no constructor; see
-- Note [Pap.ofN for sat capture] in "FinishedMethod"; admitted by the
-- shared validator).
nestedPapOfNTriple :: (String, String, String)
nestedPapOfNTriple = ("ghcjvm.rts.Pap", "ofN", "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;")

-- | The exact @Con$W1@ constructor triple the rebox allocation
-- fragment uses (@Con.java@: @W1(Info, long)@; admitted by the shared
-- validator).
nestedConInitTriple :: (String, String, String)
nestedConInitTriple = ("ghcjvm.rts.Con$W1", "<init>", "(Lghcjvm/rts/Info;J)V")

-- | The exact post-construction charge triple the rebox allocation
-- fragment uses (pinned two-word logical size: 16 B; admitted by the
-- shared validator).
nestedChargeTriple :: (String, String, String)
nestedChargeTriple = ("ghcjvm.rts.AllocationCharge", "chargeAfterSuccess", "(Lghcjvm/rts/Fiber;J)V")

-- | The proposed STM admissions this family emits: none. The child
-- action enters the raise CAF through the already-admitted void
-- transfer, the handler entry enters a pure worker through the
-- already-admitted word and void transfers, and the rebox allocates
-- through the request constructor table, so the validator needs no
-- new admission.
proposedNestedPrivateAdmissions :: [(String, String, String)]
proposedNestedPrivateAdmissions = []

-- | The module-table @infos@ load window for one label, shared by
-- the nested private lanes.
loadInfo :: String -> Int -> [FinishedOp]
loadInfo owner idx =
  [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx, FArrayLoad
  ]

-- | Only the plain constructor carries a private tail. The case, let,
-- lexical, algebraic and lifecycle constructors carry resumes or
-- private infos this lowering never reads; they refuse here.
isPlainAlt :: RefBodyAlt -> Bool
isPlainAlt RefBodyAlt{} = True
isPlainAlt _ = False
