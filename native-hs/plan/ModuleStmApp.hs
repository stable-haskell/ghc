-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-shape facts and diagnosis for the STM primop-application
-- bodies in the captured @CatchStmEntry@ frontend output (SHA
-- @00f3bcc630685bbb3d42604c818f23c13832781f44d617afa0de25c290b2f248@).
--
-- SOURCE ONLY: this module recognizes exact 'Jstg.Ast' shapes and names
-- precise facts or the first deviation. It performs NO method lowering,
-- NO emission, and NO plan/producer/assembly edits.
--
-- Operand roles are proved from positions and binder provenance in the
-- capture, never from binding names: in @catchSTM#@ the first operand is
-- the child action, the second is the handler, and the third is the
-- erased @void#@ token.
--
-- Nested-sat geometry (production @writeProtected@: @tv@, @void@): the
-- entry body is a spine of nested non-recursive single-purpose sat
-- lets ending in the @catchSTM#@ primop application. The outer let
-- binds @writeProtected_sat@ (ord 0) to the handler closure of two
-- formals (the lifted exception plus one erased void) whose body is a
-- case tree ending in a constructor; the inner let rebinds
-- @writeProtected_sat@ (ord 2) to the child-action closure of one
-- erased void formal whose body applies the owned worker; the primop
-- reads @[child, handler, void#]@. 'flattenCatchSats' follows exactly
-- this spine (nested recursive groups and @let-no-escape@ bodies
-- refuse); each sat is classified by 'catchSatForm' into the
-- existing single-void action form or the two-formal exception-plus-
-- void handler form, and 'checkCatchOp' admits the primop only when
-- the child is an action-form sat and the handler is a sat or an
-- owned global.
--
-- Capture deviations from the brief, implemented truthfully:
--
-- * @bypassLeft@ applies @catchSTM#@ directly to two owned globals
--   (@retryBody@, @bomb@) with no enclosing sat let. The (a) lane
--   requires at least one sat binding, so that body is refused by the
--   missing-sat message rather than admitted.
--
-- * @$wentryRetryBypass@ applies @atomically#@ as a case scrutinee but
--   has no outer @newTVar#@ case, no @readTVarIO#@ case, and no integer
--   arithmetic. The (c) facts record those skeleton flags as @no@ for
--   that entry instead of demanding the full transact-then-observe
--   skeleton everywhere.
--
-- * An entry whose body is an outer @newTVar#@ case that also contains
--   an @atomically#@ scrutinee (the three @entrySuccess@-family
--   workers) matches both (c) and (d). 'summarizeStmAppDiagnosis'
--   reports the composed (c) skeleton there; the (d) building-block
--   facts remain available through the per-shape diagnosis functions.
--
-- RTS protocols cited by the deferral messages (read-only, owned by
-- the RTS; the S4 lowering must use them, dispatch lowering itself is
-- deferred, never silently admitted):
--
-- * @catchSTM#@: @CatchFrame.pushCompiled@ (compiled triple) with
--   @STM_RETRY@ propagation, plus @StmTxn@ nest/merge/restore with
--   return-merge and trampoline-restore.
-- * @catchRetry#@: @CatchRetryFrame.push@ with the phase protocol plus
--   @Stm.enterNullaryAction@.
-- * @atomically#@: @AtomicallyFrame.push@ with @Stm.enterNullaryAction@
--   and the park/resume discipline.
module ModuleStmApp
  ( StmAppKind (..)
  , CatchStmAppShape (..)
  , CatchSatForm (..)
  , CatchRetryAppShape (..)
  , AtomicallyAppShape (..)
  , NewTVarAppShape (..)
  , ReadTVarIOAppShape (..)
  , flattenCatchSats
  , catchSatForm
  , catchStmNestedSats
  , catchStmAppShape
  , catchStmAppFacts
  , catchStmAppDiagnosis
  , catchStmDeferral
  , catchRetryAppShape
  , catchRetryAppFacts
  , catchRetryAppDiagnosis
  , catchRetryDeferral
  , atomicallyAppShape
  , atomicallyAppFacts
  , atomicallyAppDiagnosis
  , atomicallyDeferral
  , newTVarAppShape
  , newTVarAppFacts
  , newTVarAppDiagnosis
  , newTVarFactsMessage
  , readTVarIOAppShape
  , readTVarIOAppFacts
  , readTVarIOAppDiagnosis
  , readTVarIOFactsMessage
  , summarizeStmAppDiagnosis
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstOperation (..)
  , AstRep (AstRep)
  , AstRhs (..)
  , Entity (BindingEntity)
  , astItems
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  )

-- | Which STM family an entry belongs to. Used only to route
-- 'summarizeStmAppDiagnosis' to the matching per-shape diagnosis.
data StmAppKind
  = KindCatchStm
  | KindCatchRetry
  | KindAtomically
  | KindNewTVar
  | KindReadTVarIO
  deriving (Eq, Show)

-- | Facts for a @catchSTM#@ protected application: the enclosing entry,
-- the sat binder identities in source order, the variables they
-- capture, and the child/handler operand identities by position.
data CatchStmAppShape = CatchStmAppShape
  { csaEntry :: LM.Identity
  , csaSats :: [AstIdent]
  , csaCaptures :: [AstIdent]
  , csaChild :: AstIdent
  , csaHandler :: AstIdent
  } deriving (Eq, Show)

-- | Facts for a @catchRetry#@ application: the entry and the owned
-- global left/right operand identities by position.
data CatchRetryAppShape = CatchRetryAppShape
  { craEntry :: LM.Identity
  , craLeft :: AstIdent
  , craRight :: AstIdent
  } deriving (Eq, Show)

-- | Facts for an @atomically#@ case scrutinee: the entry, the action
-- operand identity, and which parts of the transact-then-observe
-- skeleton are present (outer @newTVar#@ case, @readTVarIO#@ observe
-- case, integer arithmetic continuation).
data AtomicallyAppShape = AtomicallyAppShape
  { aaaEntry :: LM.Identity
  , aaaAction :: AstIdent
  , aaaHasNewTVarOuter :: Bool
  , aaaHasReadTVarIO :: Bool
  , aaaHasIntArith :: Bool
  } deriving (Eq, Show)

-- | Facts for a @newTVar#@ case skeleton: the entry, the owned static
-- initial-value identity, and the unlifted TVar binder.
data NewTVarAppShape = NewTVarAppShape
  { nvaEntry :: LM.Identity
  , nvaInitial :: AstIdent
  , nvaBinder :: AstIdent
  } deriving (Eq, Show)

-- | Facts for a @readTVarIO#@ case skeleton: the entry, the local
-- TVar identity, and the lifted result binder.
data ReadTVarIOAppShape = ReadTVarIOAppShape
  { rvaEntry :: LM.Identity
  , rvaTVar :: AstIdent
  , rvaBinder :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a @catchSTM#@ protected application by its full inventory
-- identity. Generated names play no role.
catchStmAppShape :: AstDoc -> LM.Identity -> Bool
catchStmAppShape doc wanted =
  either (const False) (const True) (catchStmAppDiagnosis doc wanted)

-- | Total recognition over 'catchStmAppDiagnosis'.
catchStmAppFacts :: AstDoc -> LM.Identity -> Maybe CatchStmAppShape
catchStmAppFacts doc wanted =
  either (const Nothing) Just (catchStmAppDiagnosis doc wanted)

-- | Recognize a @catchRetry#@ application by its full inventory identity.
catchRetryAppShape :: AstDoc -> LM.Identity -> Bool
catchRetryAppShape doc wanted =
  either (const False) (const True) (catchRetryAppDiagnosis doc wanted)

-- | Total recognition over 'catchRetryAppDiagnosis'.
catchRetryAppFacts :: AstDoc -> LM.Identity -> Maybe CatchRetryAppShape
catchRetryAppFacts doc wanted =
  either (const Nothing) Just (catchRetryAppDiagnosis doc wanted)

-- | Recognize an @atomically#@ case scrutinee by its full inventory
-- identity.
atomicallyAppShape :: AstDoc -> LM.Identity -> Bool
atomicallyAppShape doc wanted =
  either (const False) (const True) (atomicallyAppDiagnosis doc wanted)

-- | Total recognition over 'atomicallyAppDiagnosis'.
atomicallyAppFacts :: AstDoc -> LM.Identity -> Maybe AtomicallyAppShape
atomicallyAppFacts doc wanted =
  either (const Nothing) Just (atomicallyAppDiagnosis doc wanted)

-- | Recognize a @newTVar#@ case skeleton by its full inventory identity.
newTVarAppShape :: AstDoc -> LM.Identity -> Bool
newTVarAppShape doc wanted =
  either (const False) (const True) (newTVarAppDiagnosis doc wanted)

-- | Total recognition over 'newTVarAppDiagnosis'.
newTVarAppFacts :: AstDoc -> LM.Identity -> Maybe NewTVarAppShape
newTVarAppFacts doc wanted =
  either (const Nothing) Just (newTVarAppDiagnosis doc wanted)

-- | Recognize a @readTVarIO#@ case skeleton by its full inventory
-- identity.
readTVarIOAppShape :: AstDoc -> LM.Identity -> Bool
readTVarIOAppShape doc wanted =
  either (const False) (const True) (readTVarIOAppDiagnosis doc wanted)

-- | Total recognition over 'readTVarIOAppDiagnosis'.
readTVarIOAppFacts :: AstDoc -> LM.Identity -> Maybe ReadTVarIOAppShape
readTVarIOAppFacts doc wanted =
  either (const Nothing) Just (readTVarIOAppDiagnosis doc wanted)

-- | Deferral for a matched @catchSTM#@ shape: names the exact RTS
-- protocol the S4 lowering must use. Dispatch lowering itself is
-- deferred, never silently admitted.
catchStmDeferral :: CatchStmAppShape -> String
catchStmDeferral shape =
  "stm catchSTM# protected application at " ++ LM.identName (csaEntry shape)
  ++ " deferred: S4 lowering must use CatchFrame.pushCompiled with StmTxn nest/merge/restore"
  ++ " plus return-merge and trampoline-restore; STM_RETRY propagates past the handler;"
  ++ " dispatch lowering is deferred, never silently admitted"

-- | Deferral for a matched @catchRetry#@ shape.
catchRetryDeferral :: CatchRetryAppShape -> String
catchRetryDeferral shape =
  "stm catchRetry# application at " ++ LM.identName (craEntry shape)
  ++ " deferred: S4 lowering must use CatchRetryFrame.push with Stm.enterNullaryAction phase protocol;"
  ++ " dispatch lowering is deferred, never silently admitted"

-- | Deferral for a matched @atomically#@ shape.
atomicallyDeferral :: AtomicallyAppShape -> String
atomicallyDeferral shape =
  "stm atomically# application at " ++ LM.identName (aaaEntry shape)
  ++ " deferred: action " ++ identNameOf (aaaAction shape)
  ++ "; skeleton outer newTVar case " ++ yesNo (aaaHasNewTVarOuter shape)
  ++ ", readTVarIO observe " ++ yesNo (aaaHasReadTVarIO shape)
  ++ ", int arithmetic " ++ yesNo (aaaHasIntArith shape)
  ++ "; S4 lowering must use AtomicallyFrame.push with Stm.enterNullaryAction"
  ++ " and park/resume discipline; dispatch lowering is deferred, never silently admitted"

-- | Facts message for a matched @newTVar#@ skeleton. Skeletons carry
-- facts only; there is no S4 dispatch lowering to defer.
newTVarFactsMessage :: NewTVarAppShape -> String
newTVarFactsMessage shape =
  "stm newTVar# case skeleton recorded at " ++ LM.identName (nvaEntry shape)
  ++ ": initial value " ++ identNameOf (nvaInitial shape)
  ++ ", TVar binder " ++ identNameOf (nvaBinder shape)
  ++ "; skeleton facts only, no S4 dispatch lowering"

-- | Facts message for a matched @readTVarIO#@ skeleton.
readTVarIOFactsMessage :: ReadTVarIOAppShape -> String
readTVarIOFactsMessage shape =
  "stm readTVarIO# case skeleton recorded at " ++ LM.identName (rvaEntry shape)
  ++ ": TVar " ++ identNameOf (rvaTVar shape)
  ++ ", binder " ++ identNameOf (rvaBinder shape)
  ++ "; skeleton facts only, no S4 dispatch lowering"

-- ------------------------------------------------ shared inventory

-- | The wanted identity names a top-level value of this document.
inModule :: AstDoc -> LM.Identity -> Bool
inModule doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && LM.identModule wanted == astModule doc
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | Every top-level binding with its recursive-group flag.
topBinds :: AstDoc -> [(Bool, AstBinder, AstRhs)]
topBinds doc = concatMap flatten (astItems doc)
  where
    flatten :: AstItem -> [(Bool, AstBinder, AstRhs)]
    flatten (AstBindGroup rec binds) = map (toRow rec) binds
    flatten (AstString _ _) = []
    toRow :: Bool -> AstBind -> (Bool, AstBinder, AstRhs)
    toRow rec (AstBind binder rhs) = (rec, binder, rhs)

-- | Locate one non-recursive top-level binding by full identity.
lookupEntry :: String -> AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
lookupEntry family doc wanted = case matches of
  [] -> Left (family ++ " entry is missing from the source document")
  [(False, binder, rhs)] -> Right (binder, rhs)
  [(True, _, _)] -> Left (family ++ " source entry belongs to a recursive binding group")
  _ -> Left (family ++ " entry is not unique in the source document")
  where
    matches :: [(Bool, AstBinder, AstRhs)]
    matches =
      [ row
      | row@(_, binder, _) <- topBinds doc
      , bindingIdentity (binderIdent binder) == Just wanted
      ]

-- | A top-level value identity from a binding position.
bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name _ ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) Nothing)
bindingIdentity _ = Nothing

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted void operand.
voidGlobal :: AstIdent
voidGlobal =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | An erased local void formal: a local @v@-namespace binder with no
-- representations.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && ordInRange ordinal
  _ -> False

-- | A local @v@-namespace identity (no unit or module).
isLocalIdent :: AstIdent -> Bool
isLocalIdent (AstIdent BindingEntity Nothing Nothing "v" name _ ordinal) =
  not (null name) && ordInRange ordinal
isLocalIdent _ = False

ordInRange :: Maybe Integer -> Bool
ordInRange Nothing = True
ordInRange (Just n) = 0 <= n && n <= 2147483647

isLiftedResult :: Maybe [AstRep] -> Bool
isLiftedResult typeReps = typeReps == Just [AstRep "lifted"]

identNameOf :: AstIdent -> String
identNameOf (AstIdent _ _ _ _ name _ _) = name

yesNo :: Bool -> String
yesNo True = "yes"
yesNo False = "no"

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). The name/function collectors
-- below accumulate through a difference list instead of left-nested
-- '(++)' appends, so each body is traversed once; per-sat and
-- per-body 'Set' indexes (keyed on 'show' spellings: 'LM.Identity'
-- is 'Eq'-only) replace the repeated 'elem' scans; 'flattenCatchSats'
-- threads its accumulator as a difference list. Single probes over
-- tiny tables stay linear scans. Emission order and refusal behavior
-- are unchanged.
opNamesIx :: [String] -> Set.Set String
opNamesIx = Set.fromList

-- | Every primop name occurring anywhere in an expression body.
collectOpNames :: AstExpr -> [String]
collectOpNames expr = collectOpNamesD expr []
collectOpNamesD :: AstExpr -> [String] -> [String]
collectOpNamesD expr rest = case expr of
  AstApp _ _ -> rest
  AstLit _ -> rest
  AstCon _ _ _ -> rest
  AstOp op _ _ _ -> case op of
    PrimOp name -> name : rest
    PrimCall _ _ -> rest
    ForeignDynamic _ _ -> rest
    ForeignStatic _ _ _ _ -> rest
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
collectBindOpNamesD (AstBind _ rhs) rest = rhsOpNamesD rhs rest

rhsOpNamesD :: AstRhs -> [String] -> [String]
rhsOpNamesD (AstClosure _ _ _ _ body _ _) rest = collectOpNamesD body rest
rhsOpNamesD (AstConRhs _ _ _ _) rest = rest

-- | Every applied function identity occurring anywhere in a body,
-- including inside nested lets and case alternatives.
collectAppFuns :: AstExpr -> [AstIdent]
collectAppFuns expr = collectAppFunsD expr []
collectAppFunsD :: AstExpr -> [AstIdent] -> [AstIdent]
collectAppFunsD expr rest = case expr of
  AstApp fun _ -> fun : rest
  AstLit _ -> rest
  AstCon _ _ _ -> rest
  AstOp _ _ _ _ -> rest
  AstCase scrut _ _ alts ->
    collectAppFunsD scrut (foldr (\alt acc -> collectAltAppFunsD alt acc) rest alts)
  AstLet _ binds body ->
    foldr (\bind acc -> collectBindAppFunsD bind acc) (collectAppFunsD body rest) binds
  AstLetNoEscape _ binds body ->
    foldr (\bind acc -> collectBindAppFunsD bind acc) (collectAppFunsD body rest) binds
  AstTick _ body -> collectAppFunsD body rest

collectAltAppFunsD :: AstAlt -> [AstIdent] -> [AstIdent]
collectAltAppFunsD (AstAlt _ _ rhs) rest = collectAppFunsD rhs rest

collectBindAppFunsD :: AstBind -> [AstIdent] -> [AstIdent]
collectBindAppFunsD (AstBind _ rhs) rest = rhsAppFunsD rhs rest

rhsAppFunsD :: AstRhs -> [AstIdent] -> [AstIdent]
rhsAppFunsD (AstClosure _ _ _ _ body _ _) rest = collectAppFunsD body rest
rhsAppFunsD (AstConRhs _ _ _ _) rest = rest

-- | One @atomically#@ occurrence used as a case scrutinee: the full
-- operand list (arity is checked by the diagnosis) and the result
-- representations.
data AtomicallySite = AtomicallySite
  { siteArgs :: [AstArg]
  , siteResults :: [AstRep]
  } deriving (Eq, Show)

-- | Every @atomically#@ case scrutinee in a body.
atomicallySites :: AstExpr -> [AtomicallySite]
atomicallySites expr = case expr of
  AstApp _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp _ _ _ _ -> []
  AstCase scrut _ _ alts ->
    scrutAtomicallySites scrut ++ concatMap collectAltSites alts
  AstLet _ binds body ->
    concatMap collectBindSites binds ++ atomicallySites body
  AstLetNoEscape _ binds body ->
    concatMap collectBindSites binds ++ atomicallySites body
  AstTick _ body -> atomicallySites body

scrutAtomicallySites :: AstExpr -> [AtomicallySite]
scrutAtomicallySites scrut = case scrut of
  AstOp op args reps _ -> case op of
    PrimOp name
      | name == "atomically#" -> [AtomicallySite args reps]
      | otherwise -> []
    PrimCall _ _ -> []
    ForeignDynamic _ _ -> []
    ForeignStatic _ _ _ _ -> []
  AstApp _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstCase _ _ _ _ -> []
  AstLet _ _ _ -> []
  AstLetNoEscape _ _ _ -> []
  AstTick _ _ -> []

collectAltSites :: AstAlt -> [AtomicallySite]
collectAltSites (AstAlt _ _ rhs) = atomicallySites rhs

collectBindSites :: AstBind -> [AtomicallySite]
collectBindSites (AstBind _ rhs) = rhsSites rhs

rhsSites :: AstRhs -> [AtomicallySite]
rhsSites (AstClosure _ _ _ _ body _ _) = atomicallySites body
rhsSites (AstConRhs _ _ _ _) = []

-- | Full identities of every top-level binding in the document: the
-- owned-worker set a sat body must reference.
ownedGlobals :: AstDoc -> [LM.Identity]
ownedGlobals doc = concatMap toKey (topBinds doc)
  where
    toKey :: (Bool, AstBinder, AstRhs) -> [LM.Identity]
    toKey (_, binder, _) = case bindingIdentity (binderIdent binder) of
      Just key -> [key]
      Nothing -> []

-- | True when the identity names an owned top-level binding.
isOwned :: [LM.Identity] -> AstIdent -> Bool
isOwned owned ident = case bindingIdentity ident of
  Just key -> key `elem` owned
  Nothing -> False

-- | 'Set' variant of 'isOwned' over a per-sat index: exact on all
-- inputs, since membership is all the probe needs.
isOwnedIx :: Set.Set String -> AstIdent -> Bool
isOwnedIx ownedIx ident = case bindingIdentity ident of
  Just key -> Set.member (show key) ownedIx
  Nothing -> False

-- ------------------------------------------------ catchSTM# shape

-- | Diagnose one identity against the @catchSTM#@ protected-application
-- family: 'Right' carries the entry, sat, capture, child and handler
-- facts; 'Left' names the first source deviation.
catchStmAppDiagnosis :: AstDoc -> LM.Identity -> Either String CatchStmAppShape
catchStmAppDiagnosis doc wanted = do
  (formals, owned, binds, finalBody) <- catchStmSpine doc wanted
  satFacts <- mapM (catchSatForm formals owned) binds
  checkCatchOp wanted owned satFacts finalBody

-- | The flattened classified sat spine of one @catchSTM#@ entry: each
-- sat identity with its captures, proven form and source binding, in
-- source order (outermost first). Runs the same spine proof and the
-- same per-sat classification as 'catchStmAppDiagnosis', so sibling
-- lowerings never re-derive scope.
catchStmNestedSats :: AstDoc -> LM.Identity -> Either String [(AstIdent, [AstIdent], CatchSatForm, AstBind)]
catchStmNestedSats doc wanted = do
  (formals, owned, binds, _finalBody) <- catchStmSpine doc wanted
  mapM (classifySat formals owned) binds
  where
    classifySat :: [AstIdent] -> [LM.Identity] -> AstBind -> Either String (AstIdent, [AstIdent], CatchSatForm, AstBind)
    classifySat formals owned bind = do
      (satIdent, satFree, satForm) <- catchSatForm formals owned bind
      Right (satIdent, satFree, satForm, bind)

-- | The shared spine proof behind 'catchStmAppDiagnosis' and
-- 'catchStmNestedSats': the entry formals, the owned-worker set, the
-- flattened sat bindings in source order, and the final primop body.
catchStmSpine :: AstDoc -> LM.Identity -> Either String ([AstIdent], [LM.Identity], [AstBind], AstExpr)
catchStmSpine doc wanted = do
  unless (inModule doc wanted)
    (Left "stm catchSTM# entry identity is outside the source module inventory")
  (binder, rhs) <- lookupEntry "stm catchSTM#" doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left "stm catchSTM# entry is not a closure"
    AstClosure update _ _ args body typeReps _ -> do
      unless (update == "reentrant")
        (Left "stm catchSTM# entry is not a reentrant closure")
      unless (isLiftedResult typeReps)
        (Left "stm catchSTM# entry result is not lifted")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm catchSTM# entry binder is not lifted")
      formals <- entryIdents args
      case body of
        AstLet False sats opBody -> do
          (allSats, finalBody) <- flattenCatchSats sats opBody
          Right (formals, owned, allSats, finalBody)
        AstLet True _ _ ->
          Left "stm catchSTM# sat group is recursive"
        AstLetNoEscape _ _ _ ->
          Left "stm catchSTM# body is not an enclosing sat let"
        AstOp op _ _ _ -> case op of
          PrimOp name
            | name == "catchSTM#" ->
                Left "stm catchSTM# application lacks its enclosing sat let"
            | otherwise ->
                Left ("stm catchSTM# body names a different primop: " ++ name)
          PrimCall _ _ ->
            Left "stm catchSTM# body names a different operation"
          ForeignDynamic _ _ ->
            Left "stm catchSTM# body names a different operation"
          ForeignStatic _ _ _ _ ->
            Left "stm catchSTM# body names a different operation"
        AstApp _ _ ->
          Left "stm catchSTM# body is not an enclosing sat let"
        AstLit _ ->
          Left "stm catchSTM# body is not an enclosing sat let"
        AstCon _ _ _ ->
          Left "stm catchSTM# body is not an enclosing sat let"
        AstCase _ _ _ _ ->
          Left "stm catchSTM# body is not an enclosing sat let"
        AstTick _ _ ->
          Left "stm catchSTM# body is not an enclosing sat let"
  where
    owned :: [LM.Identity]
    owned = ownedGlobals doc
    entryIdents :: [AstBinder] -> Either String [AstIdent]
    entryIdents = Right . map binderIdent

-- | Check one sat binding: a closed reentrant single-void-formal
-- closure whose body transitively applies an owned worker. Returns
-- the sat identity with its captured variables.
checkCatchSat :: [AstIdent] -> [LM.Identity] -> AstBind -> Either String (AstIdent, [AstIdent])
checkCatchSat formals owned (AstBind satBinder satRhs) = case satRhs of
  AstConRhs _ _ _ _ -> Left "stm catchSTM# sat is not a closure"
  AstClosure satUpdate _ satFree satArgs satBody satReps _ -> do
    unless (satUpdate == "reentrant")
      (Left "stm catchSTM# sat is not reentrant")
    unless (isLiftedResult satReps)
      (Left "stm catchSTM# sat result is not lifted")
    unless (binderReps satBinder == [AstRep "lifted"])
      (Left "stm catchSTM# sat binder is not lifted")
    case satArgs of
      [voidFormal] ->
        unless (isVoidFormal voidFormal)
          (Left "stm catchSTM# sat does not take exactly one erased void formal")
      _ -> Left "stm catchSTM# sat does not take exactly one erased void formal"
    let satIdent = binderIdent satBinder
        -- See Note [B3 Native Plan Stm Perf]: per-sat 'Set' indexes
        -- shared across the sat's own probes replace the nested scans.
        formalIx = Set.fromList (map show formals)
        ownedIx = Set.fromList (map show owned)
    unless (isLocalIdent satIdent)
      (Left "stm catchSTM# sat binder is not a local identity")
    unless (all (`Set.member` formalIx) (map show satFree))
      (Left "stm catchSTM# sat captures an out-of-scope variable")
    unless (any (isOwnedIx ownedIx) (collectAppFuns satBody))
      (Left "stm catchSTM# sat does not reference an owned worker")
    Right (satIdent, satFree)

-- | The proven form of one flattened sat binding: the action form
-- takes exactly one erased void formal (the existing 'checkCatchSat'
-- rule); the handler form takes the lifted exception formal plus one
-- erased void formal (production @writeProtected@ outer sat).
data CatchSatForm = CatchSatAction | CatchSatHandler
  deriving (Eq, Show)

-- | Follow the nested non-recursive sat spine: an outer sat let whose
-- body is another non-recursive sat let contributes both binders in
-- source order (outermost first) and the walk continues into the
-- inner body, ending at the final primop body. A nested recursive
-- group or a @let-no-escape@ body refuses: neither is a proven
-- capture geometry.
flattenCatchSats :: [AstBind] -> AstExpr -> Either String ([AstBind], AstExpr)
flattenCatchSats sats body = go (sats ++) body
  where
    -- See Note [B3 Native Plan Stm Perf]: the accumulator is a
    -- difference list, so nested sat lets flatten in one linear pass
    -- instead of re-copying the left spine per level.
    go :: ([AstBind] -> [AstBind]) -> AstExpr -> Either String ([AstBind], AstExpr)
    go acc (AstLet False more rest) = go (acc . (more ++)) rest
    go _ (AstLet True _ _) =
      Left "stm catchSTM# nested sat group is recursive"
    go _ (AstLetNoEscape _ _ _) =
      Left "stm catchSTM# body is not an enclosing sat let"
    go acc final = Right (acc [], final)

-- | Classify one flattened sat binding into its proven form: a
-- two-formal closure takes the handler rule, anything else takes the
-- existing action rule (which fails closed on non-closures and on
-- non-single-void formals).
catchSatForm :: [AstIdent] -> [LM.Identity] -> AstBind -> Either String (AstIdent, [AstIdent], CatchSatForm)
catchSatForm formals owned bind@(AstBind _ rhs) = case rhs of
  AstClosure _ _ _ args _ _ _
    | length args == 2 -> do
        (satIdent, satFree) <- checkCatchSatHandler formals owned bind
        Right (satIdent, satFree, CatchSatHandler)
  _ -> do
    (satIdent, satFree) <- checkCatchSat formals owned bind
    Right (satIdent, satFree, CatchSatAction)

-- | Check one handler-form sat binding: a closed reentrant closure of
-- exactly two formals (the lifted exception formal plus one erased
-- void formal) whose body transitively applies an owned worker.
-- Every property except the formal count matches 'checkCatchSat'.
checkCatchSatHandler :: [AstIdent] -> [LM.Identity] -> AstBind -> Either String (AstIdent, [AstIdent])
checkCatchSatHandler formals owned (AstBind satBinder satRhs) = case satRhs of
  AstConRhs _ _ _ _ -> Left "stm catchSTM# sat is not a closure"
  AstClosure satUpdate _ satFree satArgs satBody satReps _ -> do
    unless (satUpdate == "reentrant")
      (Left "stm catchSTM# sat is not reentrant")
    unless (isLiftedResult satReps)
      (Left "stm catchSTM# sat result is not lifted")
    unless (binderReps satBinder == [AstRep "lifted"])
      (Left "stm catchSTM# sat binder is not lifted")
    case satArgs of
      [excFormal, voidFormal] -> do
        unless (isLiftedLocal excFormal)
          (Left "stm catchSTM# handler sat does not take the exception formal plus one erased void formal")
        unless (isVoidFormal voidFormal)
          (Left "stm catchSTM# handler sat does not take the exception formal plus one erased void formal")
      _ -> Left "stm catchSTM# handler sat does not take the exception formal plus one erased void formal"
    let satIdent = binderIdent satBinder
        -- See Note [B3 Native Plan Stm Perf]: per-sat 'Set' indexes
        -- shared across the sat's own probes replace the nested scans.
        formalIx = Set.fromList (map show formals)
        ownedIx = Set.fromList (map show owned)
    unless (isLocalIdent satIdent)
      (Left "stm catchSTM# sat binder is not a local identity")
    unless (all (`Set.member` formalIx) (map show satFree))
      (Left "stm catchSTM# sat captures an out-of-scope variable")
    unless (any (isOwnedIx ownedIx) (collectAppFuns satBody))
      (Left "stm catchSTM# sat does not reference an owned worker")
    Right (satIdent, satFree)

-- | Check the @catchSTM#@ application against its enclosing sats.
checkCatchOp :: LM.Identity -> [LM.Identity] -> [(AstIdent, [AstIdent], CatchSatForm)] -> AstExpr -> Either String CatchStmAppShape
checkCatchOp wanted owned satFacts opBody = case opBody of
  AstOp op args reps _ -> case op of
    PrimOp name
      | name == "catchSTM#" -> checkCatchArgs wanted owned satFacts args reps
      | otherwise -> Left ("stm catchSTM# body names a different primop: " ++ name)
    PrimCall _ _ -> Left "stm catchSTM# body names a different operation"
    ForeignDynamic _ _ -> Left "stm catchSTM# body names a different operation"
    ForeignStatic _ _ _ _ -> Left "stm catchSTM# body names a different operation"
  AstApp _ _ -> Left "stm catchSTM# body is not a catchSTM# primop application"
  AstLit _ -> Left "stm catchSTM# body is not a catchSTM# primop application"
  AstCon _ _ _ -> Left "stm catchSTM# body is not a catchSTM# primop application"
  AstCase _ _ _ _ -> Left "stm catchSTM# body is not a catchSTM# primop application"
  AstLet _ _ _ -> Left "stm catchSTM# body is not a catchSTM# primop application"
  AstLetNoEscape _ _ _ -> Left "stm catchSTM# body is not a catchSTM# primop application"
  AstTick _ _ -> Left "stm catchSTM# body is not a catchSTM# primop application"

checkCatchArgs :: LM.Identity -> [LM.Identity] -> [(AstIdent, [AstIdent], CatchSatForm)] -> [AstArg] -> [AstRep] -> Either String CatchStmAppShape
checkCatchArgs wanted owned satFacts args reps = case args of
  [childArg, handlerArg, voidArg] -> do
    unless (reps == [AstRep "lifted"])
      (Left "stm catchSTM# result is not lifted")
    child <- case childArg of
      AstVar ident -> Right ident
      AstLitArg _ -> Left "stm catchSTM# operand is not a variable"
    handler <- case handlerArg of
      AstVar ident -> Right ident
      AstLitArg _ -> Left "stm catchSTM# operand is not a variable"
    case voidArg of
      AstVar ident ->
        unless (ident == voidGlobal)
          (Left "stm catchSTM# void token is not the erased void#")
      AstLitArg _ -> Left "stm catchSTM# void token is not the erased void#"
    unless (child `elem` actionIdents)
      (Left "stm catchSTM# child is not a sat action")
    unless (handler `elem` satIdents || isOwned owned handler)
      (Left "stm catchSTM# handler is neither a sat nor an owned global")
    Right (CatchStmAppShape wanted satIdents (concatMap sndOf satFacts) child handler)
  _ -> Left "stm catchSTM# application does not take exactly three operands"
  where
    satIdents :: [AstIdent]
    satIdents = map fstOf satFacts
    actionIdents :: [AstIdent]
    actionIdents = [ident | (ident, _, form) <- satFacts, form == CatchSatAction]
    fstOf :: (AstIdent, [AstIdent], CatchSatForm) -> AstIdent
    fstOf (ident, _, _) = ident
    sndOf :: (AstIdent, [AstIdent], CatchSatForm) -> [AstIdent]
    sndOf (_, captures, _) = captures

-- ------------------------------------------------ catchRetry# shape

-- | Diagnose one identity against the @catchRetry#@ family.
catchRetryAppDiagnosis :: AstDoc -> LM.Identity -> Either String CatchRetryAppShape
catchRetryAppDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left "stm catchRetry# entry identity is outside the source module inventory")
  (binder, rhs) <- lookupEntry "stm catchRetry#" doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left "stm catchRetry# entry is not a closure"
    AstClosure update _ _ args body typeReps _ -> do
      unless (update == "reentrant")
        (Left "stm catchRetry# entry is not a reentrant closure")
      unless (isLiftedResult typeReps)
        (Left "stm catchRetry# entry result is not lifted")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm catchRetry# entry binder is not lifted")
      case args of
        [voidFormal] ->
          unless (isVoidFormal voidFormal)
            (Left "stm catchRetry# entry does not take exactly one erased void formal")
        _ -> Left "stm catchRetry# entry does not take exactly one erased void formal"
      case body of
        AstOp op opArgs reps _ -> case op of
          PrimOp name
            | name == "catchRetry#" -> checkCatchRetryArgs wanted owned opArgs reps
            | otherwise -> Left ("stm catchRetry# body names a different primop: " ++ name)
          PrimCall _ _ -> Left "stm catchRetry# body names a different operation"
          ForeignDynamic _ _ -> Left "stm catchRetry# body names a different operation"
          ForeignStatic _ _ _ _ -> Left "stm catchRetry# body names a different operation"
        AstApp _ _ -> Left "stm catchRetry# body is not a primop application"
        AstLit _ -> Left "stm catchRetry# body is not a primop application"
        AstCon _ _ _ -> Left "stm catchRetry# body is not a primop application"
        AstCase _ _ _ _ -> Left "stm catchRetry# body is not a primop application"
        AstLet _ _ _ -> Left "stm catchRetry# application is not a direct saturated application"
        AstLetNoEscape _ _ _ -> Left "stm catchRetry# application is not a direct saturated application"
        AstTick _ _ -> Left "stm catchRetry# body is not a primop application"
  where
    owned :: [LM.Identity]
    owned = ownedGlobals doc

checkCatchRetryArgs :: LM.Identity -> [LM.Identity] -> [AstArg] -> [AstRep] -> Either String CatchRetryAppShape
checkCatchRetryArgs wanted owned args reps = case args of
  [leftArg, rightArg, voidArg] -> do
    unless (reps == [AstRep "lifted"])
      (Left "stm catchRetry# result is not lifted")
    left <- case leftArg of
      AstVar ident
        | isOwned owned ident -> Right ident
        | otherwise -> Left "stm catchRetry# operand is not an owned global"
      AstLitArg _ -> Left "stm catchRetry# operand is not an owned global"
    right <- case rightArg of
      AstVar ident
        | isOwned owned ident -> Right ident
        | otherwise -> Left "stm catchRetry# operand is not an owned global"
      AstLitArg _ -> Left "stm catchRetry# operand is not an owned global"
    case voidArg of
      AstVar ident ->
        unless (ident == voidGlobal)
          (Left "stm catchRetry# void token is not the erased void#")
      AstLitArg _ -> Left "stm catchRetry# void token is not the erased void#"
    Right (CatchRetryAppShape wanted left right)
  _ -> Left "stm catchRetry# application does not take exactly three operands"

-- ------------------------------------------------ atomically# shape

-- | Diagnose one identity against the @atomically#@ family: the entry
-- takes exactly one erased void formal and its body holds exactly one
-- @atomically#@ case scrutinee. Note the capture truth that the
-- entry @type_reps@ is @["int"]@ for the @$wentry@ workers, so no
-- entry-level result representation is constrained here; only the
-- primop result must be @["lifted"]@.
atomicallyAppDiagnosis :: AstDoc -> LM.Identity -> Either String AtomicallyAppShape
atomicallyAppDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left "stm atomically# entry identity is outside the source module inventory")
  (binder, rhs) <- lookupEntry "stm atomically#" doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left "stm atomically# entry is not a closure"
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "stm atomically# entry is not a reentrant closure")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm atomically# entry binder is not lifted")
      case args of
        [voidFormal] ->
          unless (isVoidFormal voidFormal)
            (Left "stm atomically# entry does not take exactly one erased void formal")
        _ -> Left "stm atomically# entry does not take exactly one erased void formal"
      case atomicallySites body of
        [site] -> checkAtomicallySite wanted body site
        [] -> Left "stm atomically# entry has no atomically# case scrutinee"
        _ -> Left "stm atomically# entry has more than one atomically# site"

checkAtomicallySite :: LM.Identity -> AstExpr -> AtomicallySite -> Either String AtomicallyAppShape
checkAtomicallySite wanted body site = case siteArgs site of
  [actionArg, voidArg] -> do
    unless (siteResults site == [AstRep "lifted"])
      (Left "stm atomically# result is not lifted")
    action <- case actionArg of
      AstVar ident -> Right ident
      AstLitArg _ -> Left "stm atomically# action operand is not a variable"
    case voidArg of
      AstVar ident ->
        unless (ident == voidGlobal)
          (Left "stm atomically# void token is not the erased void#")
      AstLitArg _ -> Left "stm atomically# void token is not the erased void#"
    -- See Note [B3 Native Plan Stm Perf]: one traversal plus one
    -- 'Set' replaces the two traversals and three scans below.
    let opIx = opNamesIx (collectOpNames body)
    Right
      ( AtomicallyAppShape wanted action
          (isNewTVarOuter body)
          ("readTVarIO#" `Set.member` opIx)
          ("*#" `Set.member` opIx || "+#" `Set.member` opIx)
      )
  _ -> Left "stm atomically# application does not take exactly two operands"

-- | True when the entry body itself is a case on @newTVar#@: the
-- outermost transact step of the skeleton.
isNewTVarOuter :: AstExpr -> Bool
isNewTVarOuter body = case body of
  AstCase scrut _ _ _ -> case scrut of
    AstOp op _ _ _ -> case op of
      PrimOp name -> name == "newTVar#"
      PrimCall _ _ -> False
      ForeignDynamic _ _ -> False
      ForeignStatic _ _ _ _ -> False
    AstApp _ _ -> False
    AstLit _ -> False
    AstCon _ _ _ -> False
    AstCase _ _ _ _ -> False
    AstLet _ _ _ -> False
    AstLetNoEscape _ _ _ -> False
    AstTick _ _ -> False
  AstApp _ _ -> False
  AstLit _ -> False
  AstCon _ _ _ -> False
  AstOp _ _ _ _ -> False
  AstLet _ _ _ -> False
  AstLetNoEscape _ _ _ -> False
  AstTick _ _ -> False

-- ------------------------------------------------ newTVar# shape

-- | Diagnose one identity against the @newTVar#@ case-skeleton
-- family: facts only.
newTVarAppDiagnosis :: AstDoc -> LM.Identity -> Either String NewTVarAppShape
newTVarAppDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left "stm newTVar# entry identity is outside the source module inventory")
  (binder, rhs) <- lookupEntry "stm newTVar#" doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left "stm newTVar# entry is not a closure"
    AstClosure update _ _ _ body _ _ -> do
      unless (update == "reentrant")
        (Left "stm newTVar# entry is not a reentrant closure")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm newTVar# entry binder is not lifted")
      case body of
        AstCase scrut caseBinder _ _ -> case scrut of
          AstOp op opArgs reps _ -> case op of
            PrimOp name
              | name == "newTVar#" -> checkNewTVarArgs wanted caseBinder opArgs reps
              | otherwise -> Left ("stm newTVar# scrutinee names a different primop: " ++ name)
            PrimCall _ _ -> Left "stm newTVar# scrutinee names a different operation"
            ForeignDynamic _ _ -> Left "stm newTVar# scrutinee names a different operation"
            ForeignStatic _ _ _ _ -> Left "stm newTVar# scrutinee names a different operation"
          AstApp _ _ -> Left "stm newTVar# scrutinee is not a primop application"
          AstLit _ -> Left "stm newTVar# scrutinee is not a primop application"
          AstCon _ _ _ -> Left "stm newTVar# scrutinee is not a primop application"
          AstCase _ _ _ _ -> Left "stm newTVar# scrutinee is not a primop application"
          AstLet _ _ _ -> Left "stm newTVar# scrutinee is not a primop application"
          AstLetNoEscape _ _ _ -> Left "stm newTVar# scrutinee is not a primop application"
          AstTick _ _ -> Left "stm newTVar# scrutinee is not a primop application"
        AstApp _ _ -> Left "stm newTVar# skeleton is not a case"
        AstLit _ -> Left "stm newTVar# skeleton is not a case"
        AstCon _ _ _ -> Left "stm newTVar# skeleton is not a case"
        AstOp _ _ _ _ -> Left "stm newTVar# skeleton is not a case"
        AstLet _ _ _ -> Left "stm newTVar# skeleton is not a case"
        AstLetNoEscape _ _ _ -> Left "stm newTVar# skeleton is not a case"
        AstTick _ _ -> Left "stm newTVar# skeleton is not a case"

checkNewTVarArgs :: LM.Identity -> AstBinder -> [AstArg] -> [AstRep] -> Either String NewTVarAppShape
checkNewTVarArgs wanted caseBinder args reps = case args of
  [initialArg, voidArg] -> do
    unless (reps == [AstRep "unlifted"])
      (Left "stm newTVar# result is not unlifted")
    initial <- case initialArg of
      AstVar ident
        | isGlobalIdent ident -> Right ident
        | otherwise -> Left "stm newTVar# initial value is not an owned static"
      AstLitArg _ -> Left "stm newTVar# initial value is not an owned static"
    case voidArg of
      AstVar ident ->
        unless (ident == voidGlobal)
          (Left "stm newTVar# void token is not the erased void#")
      AstLitArg _ -> Left "stm newTVar# void token is not the erased void#"
    unless (isUnliftedLocal caseBinder)
      (Left "stm newTVar# binder is not an unlifted local")
    Right (NewTVarAppShape wanted initial (binderIdent caseBinder))
  _ -> Left "stm newTVar# application does not take exactly two operands"

-- | A global (unit- and module-qualified) identity.
isGlobalIdent :: AstIdent -> Bool
isGlobalIdent (AstIdent BindingEntity (Just unit) (Just modul) "v" name _ ordinal) =
  not (null unit) && not (null modul) && not (null name) && ordInRange ordinal
isGlobalIdent _ = False

-- | An unlifted local binder: a local identity with exactly the
-- @unlifted@ representation.
isUnliftedLocal :: AstBinder -> Bool
isUnliftedLocal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "unlifted"] && ordInRange ordinal
  _ -> False

-- | A lifted local binder: a local identity with exactly the @lifted@
-- representation.
isLiftedLocal :: AstBinder -> Bool
isLiftedLocal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"] && ordInRange ordinal
  _ -> False

-- ------------------------------------------------ readTVarIO# shape

-- | Diagnose one identity against the @readTVarIO#@ case-skeleton
-- family: facts only.
readTVarIOAppDiagnosis :: AstDoc -> LM.Identity -> Either String ReadTVarIOAppShape
readTVarIOAppDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left "stm readTVarIO# entry identity is outside the source module inventory")
  (binder, rhs) <- lookupEntry "stm readTVarIO#" doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left "stm readTVarIO# entry is not a closure"
    AstClosure update _ _ _ body _ _ -> do
      unless (update == "reentrant")
        (Left "stm readTVarIO# entry is not a reentrant closure")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm readTVarIO# entry binder is not lifted")
      case body of
        AstCase scrut caseBinder _ _ -> case scrut of
          AstOp op opArgs reps _ -> case op of
            PrimOp name
              | name == "readTVarIO#" -> checkReadTVarIOArgs wanted caseBinder opArgs reps
              | otherwise -> Left ("stm readTVarIO# scrutinee names a different primop: " ++ name)
            PrimCall _ _ -> Left "stm readTVarIO# scrutinee names a different operation"
            ForeignDynamic _ _ -> Left "stm readTVarIO# scrutinee names a different operation"
            ForeignStatic _ _ _ _ -> Left "stm readTVarIO# scrutinee names a different operation"
          AstApp _ _ -> Left "stm readTVarIO# scrutinee is not a primop application"
          AstLit _ -> Left "stm readTVarIO# scrutinee is not a primop application"
          AstCon _ _ _ -> Left "stm readTVarIO# scrutinee is not a primop application"
          AstCase _ _ _ _ -> Left "stm readTVarIO# scrutinee is not a primop application"
          AstLet _ _ _ -> Left "stm readTVarIO# scrutinee is not a primop application"
          AstLetNoEscape _ _ _ -> Left "stm readTVarIO# scrutinee is not a primop application"
          AstTick _ _ -> Left "stm readTVarIO# scrutinee is not a primop application"
        AstApp _ _ -> Left "stm readTVarIO# skeleton is not a case"
        AstLit _ -> Left "stm readTVarIO# skeleton is not a case"
        AstCon _ _ _ -> Left "stm readTVarIO# skeleton is not a case"
        AstOp _ _ _ _ -> Left "stm readTVarIO# skeleton is not a case"
        AstLet _ _ _ -> Left "stm readTVarIO# skeleton is not a case"
        AstLetNoEscape _ _ _ -> Left "stm readTVarIO# skeleton is not a case"
        AstTick _ _ -> Left "stm readTVarIO# skeleton is not a case"

checkReadTVarIOArgs :: LM.Identity -> AstBinder -> [AstArg] -> [AstRep] -> Either String ReadTVarIOAppShape
checkReadTVarIOArgs wanted caseBinder args reps = case args of
  [tvArg, voidArg] -> do
    unless (reps == [AstRep "lifted"])
      (Left "stm readTVarIO# result is not lifted")
    tv <- case tvArg of
      AstVar ident
        | isLocalIdent ident -> Right ident
        | otherwise -> Left "stm readTVarIO# TVar is not a local"
      AstLitArg _ -> Left "stm readTVarIO# TVar is not a local"
    case voidArg of
      AstVar ident ->
        unless (ident == voidGlobal)
          (Left "stm readTVarIO# void token is not the erased void#")
      AstLitArg _ -> Left "stm readTVarIO# void token is not the erased void#"
    unless (isLiftedLocal caseBinder)
      (Left "stm readTVarIO# binder is not a lifted local")
    Right (ReadTVarIOAppShape wanted tv (binderIdent caseBinder))
  _ -> Left "stm readTVarIO# application does not take exactly two operands"

-- ------------------------------------------------ single call site

-- | The one parent-wired call site: for an entry that mentions one of
-- the STM primops, return 'Just' the precise message — the deferral
-- (or facts) message when the shape matches, the refusal reason when
-- it deviates. Entries outside the STM family yield 'Nothing'.
-- Priority follows composition: @catchSTM#@, @catchRetry#@,
-- @atomically#@, then the @newTVar#@\/@readTVarIO#@ building blocks.
summarizeStmAppDiagnosis :: AstDoc -> LM.Identity -> Maybe String
summarizeStmAppDiagnosis doc wanted
  | not (inModule doc wanted) = Nothing
  | otherwise = case matches of
      [] -> Nothing
      [(False, _, rhs)] -> case (rhsBody rhs, firstFamily (bodyNames rhs)) of
        (Nothing, _) -> Nothing
        (_, Nothing) -> Nothing
        (Just _, Just KindCatchStm) ->
          Just (either id catchStmDeferral (catchStmAppDiagnosis doc wanted))
        (Just _, Just KindCatchRetry) ->
          Just (either id catchRetryDeferral (catchRetryAppDiagnosis doc wanted))
        (Just _, Just KindAtomically) ->
          Just (either id atomicallyDeferral (atomicallyAppDiagnosis doc wanted))
        (Just _, Just KindNewTVar) ->
          Just (either id newTVarFactsMessage (newTVarAppDiagnosis doc wanted))
        (Just _, Just KindReadTVarIO) ->
          Just (either id readTVarIOFactsMessage (readTVarIOAppDiagnosis doc wanted))
      [(True, _, rhs)] -> case firstFamily (bodyNames rhs) of
        Nothing -> Nothing
        Just KindCatchStm ->
          Just (either id catchStmDeferral (catchStmAppDiagnosis doc wanted))
        Just KindCatchRetry ->
          Just (either id catchRetryDeferral (catchRetryAppDiagnosis doc wanted))
        Just KindAtomically ->
          Just (either id atomicallyDeferral (atomicallyAppDiagnosis doc wanted))
        Just KindNewTVar ->
          Just (either id newTVarFactsMessage (newTVarAppDiagnosis doc wanted))
        Just KindReadTVarIO ->
          Just (either id readTVarIOFactsMessage (readTVarIOAppDiagnosis doc wanted))
      _ -> Just "stm application entry is not unique in the source document"
  where
    matches :: [(Bool, AstBinder, AstRhs)]
    matches =
      [ row
      | row@(_, binder, _) <- topBinds doc
      , bindingIdentity (binderIdent binder) == Just wanted
      ]
    rhsBody :: AstRhs -> Maybe AstExpr
    rhsBody (AstClosure _ _ _ _ body _ _) = Just body
    rhsBody (AstConRhs _ _ _ _) = Nothing
    bodyNames :: AstRhs -> [String]
    bodyNames current = case rhsBody current of
      Just body -> collectOpNames body
      Nothing -> []

-- | The first STM family mentioned in a body, in composition
-- priority order.
firstFamily :: [String] -> Maybe StmAppKind
-- See Note [B3 Native Plan Stm Perf]: one 'Set' serves all five
-- priority probes instead of five linear scans.
firstFamily names
  | "catchSTM#" `Set.member` ix = Just KindCatchStm
  | "catchRetry#" `Set.member` ix = Just KindCatchRetry
  | "atomically#" `Set.member` ix = Just KindAtomically
  | "newTVar#" `Set.member` ix = Just KindNewTVar
  | "readTVarIO#" `Set.member` ix = Just KindReadTVarIO
  | otherwise = Nothing
  where ix = opNamesIx names
